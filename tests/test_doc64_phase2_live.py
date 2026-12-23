"""Phase 2 runner tests with fake Codex and a fake tool host."""
from contextlib import redirect_stderr, redirect_stdout, suppress
import hashlib
import importlib.util
import io
import json
import os
from pathlib import Path
import shlex
import signal
import subprocess
import sys
import tempfile
import time
import tomllib
from types import SimpleNamespace
import unittest
from unittest.mock import patch

ROOT = Path(__file__).resolve().parents[1]
PHASE = ROOT / 'benchmarks' / 'doc64' / 'phase2'
spec = importlib.util.spec_from_file_location('doc64_phase2_live', PHASE / 'live.py')
live = importlib.util.module_from_spec(spec)
spec.loader.exec_module(live)
CPU = next(iter(set(live.CPUS) & os.sched_getaffinity(0)), None)

FAKE_CODEX = r"""
import json
import os
from pathlib import Path
import resource
import subprocess
import sys
import time

fixture = json.loads(Path(os.environ['DOC64_FIXTURE']).read_text())
assert not list(Path.cwd().iterdir())
assert Path.cwd().stat().st_mode & 0o077 == 0
if sys.argv[1:] == ['--version']:
    Path(fixture['version_seen']).touch()
    print('codex-cli fake')
    sys.exit()
assert sys.argv[1] == 'exec'
assert str(Path.cwd()) == sys.argv[sys.argv.index('-C') + 1]
assert os.sched_getaffinity(0) == {fixture['cpu']}
assert resource.getrlimit(resource.RLIMIT_AS)[0] == resource.RLIM_INFINITY
rows = json.loads(Path(fixture['results']).read_text())
assert rows[-1]['exit'] is None and rows[-1]['reason'] == 'run did not finish'
Path(fixture['argv']).write_text(json.dumps(sys.argv[1:]))
if fixture.get('native_calls'):
    override = next(arg for arg in sys.argv if arg.startswith('mcp_servers.phase2.args='))
    config = json.loads(override.split('=', 1)[1])[-1]
    state = Path(json.loads(Path(config).read_text())['state_root'])
    state.mkdir()
    (state / 'calls.jsonl').write_text(''.join(json.dumps(x) + '\n'
                                            for x in fixture['native_calls']))
if fixture.get('hang'):
    child = subprocess.Popen([sys.executable, '-c', 'import time; time.sleep(25)'])
    Path(fixture['child']).write_text(str(child.pid))
    time.sleep(25)
for event in fixture['events']:
    print(json.dumps(event), flush=True)
sys.exit(fixture.get('exit', 0))
"""

FAKE_NATIVE = r"""
import json
from pathlib import Path
import runpy
import sys
import time
import types

module = types.ModuleType('tool_host')

class HostError(RuntimeError):
    pass

class ToolHost:
    used = set()

    def __init__(self, roots, scratch):
        assert set(roots) == {'src', 'base'}
        assert Path(scratch).is_dir()
        assert scratch not in self.used
        self.used.add(scratch)
        self.index = len(self.used)

    def start(self, deadline):
        assert 0 < deadline - time.monotonic() <= 30

    def call(self, name, args, deadline, max_bytes):
        import policy
        assert 0 < deadline - time.monotonic() <= 30
        assert max_bytes == 2 * 1024 * 1024
        if name == 'die':
            raise HostError('dead host')
        if name == 'fail':
            return {'ok': False, 'text': 'failed tool'}
        if name != 'file-read' or args != {'path': 'src:anvil-git.el', 'limit': 1}:
            raise policy.Denied('bad arguments')
        return {'ok': True, 'text': f'host {self.index}'}

    def close(self):
        pass

module.ToolHost = ToolHost
module.HostError = HostError
sys.modules['tool_host'] = module
sys.argv.pop(0)
runpy.run_path(sys.argv[0], run_name='__main__')
"""

FAKE_CODE_RUN = r"""
import json
import os
from pathlib import Path
import sys

assert not list(Path.cwd().iterdir())
config_cpus = map(int, os.environ.get('ANVIL_LANE_CPUS', '10,12,13,14').split(','))
config = json.loads(Path(sys.argv[1]).read_text())
assert set(config['roots']) == {'src', 'base'}
assert int(sys.argv[2]) in config_cpus
for index, line in enumerate(sys.stdin):
    request = json.loads(line)
    assert request['jsonrpc'] == '2.0'
    assert request['method'] == ['initialize', 'notifications/initialized',
                                 'tools/list', 'tools/call'][index]
    if index == 0:
        assert request['params']['clientInfo']['name'] == 'doc64-phase2'
        result = {'capabilities': {'tools': {}}}
    elif index == 1:
        assert 'id' not in request
        continue
    elif index == 2:
        result = {'tools': [{'name': 'anvil-code-run'}]}
    else:
        assert request['params']['name'] == 'anvil-code-run'
        assert '"src:anvil-git.el"' in request['params']['arguments']['program']
        value = {'status': 'ok', 'output': 'tool output'}
        result = {'content': [{'type': 'text', 'text': json.dumps(value)}]}
    print(json.dumps({'jsonrpc': '2.0', 'id': request['id'], 'result': result}), flush=True)
assert index == 3
"""


def item(kind, stage='completed', **fields):
    return {'type': f'item.{stage}', 'item': dict(fields, type=kind)}


def answer_events(answer):
    return [item('agent_message', text=answer),
            {'type': 'turn.completed', 'usage': {'input_tokens': 100,
                                                'cached_input_tokens': 30, 'output_tokens': 10}}]


class PrepareTests(unittest.TestCase):
    def test_refuses_output_in_this_or_another_worktree(self):
        for root in live.git(ROOT, 'worktree', 'list', '--porcelain', '-z').split('\0'):
            if root.startswith('worktree '):
                with self.assertRaisesRegex(ValueError, 'outside every checkout'):
                    live.prepare(Path(root[9:]) / 'test-output')

    def test_reachable_answer_guard(self):
        with tempfile.TemporaryDirectory() as directory:
            subject = Path(directory)
            (subject / 'src' / '.git').mkdir(parents=True)

            def git_with_answer(root, command, *args):
                return {'rev-parse': 'subject', 'log': '\0benchmarks/answers.json\0'}.get(command, '')

            with patch.object(live, 'git', side_effect=git_with_answer):
                with self.assertRaisesRegex(ValueError, 'reachable in src'):
                    live.validate_subject(subject, 'subject')

    def test_checksum_failure(self):
        with tempfile.TemporaryDirectory() as directory:
            phase = Path(directory)
            (phase / 'SHA256SUMS').write_text('0  tasks.json\n')
            (phase / 'tasks.json').write_text('{}')
            with patch.multiple(live, PHASE=phase, HERE=phase):
                with self.assertRaisesRegex(ValueError, 'SHA256 mismatch'):
                    live.dataset()

    def test_manifest_requires_tasks_and_answers(self):
        with tempfile.TemporaryDirectory() as directory:
            phase = Path(directory)
            text = b'{}'
            (phase / 'SHA256SUMS').write_text(f'{hashlib.sha256(text).hexdigest()}  tasks.json\n')
            (phase / 'tasks.json').write_bytes(text)
            with patch.multiple(live, PHASE=phase, HERE=phase):
                with self.assertRaisesRegex(ValueError, 'must cover tasks.json and answers.json'):
                    live.dataset()


@unittest.skipIf(CPU is None, 'benchmark CPUs are unavailable')
class RunnerTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.prepared = tempfile.TemporaryDirectory()
        cls.addClassCleanup(cls.prepared.cleanup)
        cls.subject = Path(cls.prepared.name) / 'subject'
        live.prepare(cls.subject.parent)

    def setUp(self):
        area = tempfile.TemporaryDirectory()
        self.addCleanup(area.cleanup)
        self.out = Path(area.name)
        # Reflinks or hard links are unnecessary: the prepared inputs stay read-only.
        (self.out / 'subject').mkdir()
        for name in ('src', 'base'):
            subprocess.run(['cp', '-al', str(self.subject / name),
                            str(self.out / 'subject' / name)], check=True)
        self.fake = self.out / 'fake-codex'
        self.fake.write_text(f'#!{sys.executable}\n' + FAKE_CODEX)
        self.fake.chmod(0o700)
        self.fixture_path = self.out / 'fixture.json'
        environment = patch.dict(os.environ, DOC64_FIXTURE=str(self.fixture_path),
                                 CODEX_HOME=str(self.out / 'codex-config'))
        environment.start()
        self.addCleanup(environment.stop)
        self.expected = json.loads((PHASE / 'answers.json').read_text())['control']
        self.native = self.out / 'fake-native.py'
        self.native.write_text(FAKE_NATIVE)

    def prepare_fake(self, arm='shell', events=None, **options):
        fixture = dict(results=str(self.out / f'control-{arm}.json'), cpu=CPU,
                       events=answer_events(json.dumps(self.expected)) if events is None else events,
                       argv=str(self.out / 'argv.json'), version_seen=str(self.out / 'version'),
                       child=str(self.out / 'child'))
        self.fixture_path.write_text(json.dumps(dict(fixture, **options)))
        return SimpleNamespace(out=self.out, task='control', arm=arm, repeats=1, cpu=CPU,
                               codex=str(self.fake))

    def invoke(self, args):
        with redirect_stdout(io.StringIO()), redirect_stderr(io.StringIO()):
            status = live.run(args)
        rows = json.loads((self.out / f'{args.task}-{args.arm}.json').read_text())
        return status, rows[-1]

    def launch_native(self, arm, config, cpu):
        return [sys.executable, str(self.native), str(PHASE / 'direct_server.py'), str(config)]

    def test_prepare_has_detached_history_without_answer_paths(self):
        commit = live.dataset()['subject_commit']
        for name, revision in (('src', commit), ('base', live.BASE)):
            root = self.subject / name
            self.assertEqual(live.git(root, 'rev-parse', 'HEAD').strip(), revision)
            self.assertEqual(live.git(root, 'remote'), '')
            self.assertEqual(live.git(root, 'for-each-ref'), '')
            self.assertNotRegex(live.git(root, 'rev-list', '--objects', 'HEAD'),
                                r'(?m)(?:[/ ])answers\.json$')
            self.assertFalse(list(root.rglob('answers.json')))
        live.prepare(self.subject.parent)

    def test_correct_with_usage_metadata_and_only_final_message(self):
        answer = '\x60\x60\x60json\n' + json.dumps(self.expected) + '\n\x60\x60\x60'
        events = [item('agent_message', text='{}'), *answer_events(answer)]
        _, row = self.invoke(self.prepare_fake(events=events))
        self.assertEqual(row['verdict'], 'correct')
        self.assertEqual(row['tokens'], 80)
        self.assertEqual(row['usage']['input_tokens'], 100)
        self.assertEqual(row['answer_sha256'], hashlib.sha256(answer.encode()).hexdigest())
        self.assertEqual(row['model'], live.MODEL)
        self.assertEqual(row['codex_version'], 'codex-cli fake')
        self.assertEqual(row['base_commit'], live.BASE)
        self.assertEqual(row['cpu'], CPU)
        argv = json.loads((self.out / 'argv.json').read_text())
        self.assertIn('approval_policy="never"', argv)
        override = next(arg for arg in argv if arg.startswith('mcp_servers='))
        self.assertFalse(tomllib.loads(override)['mcp_servers']['phase2']['enabled'])

    def test_wrong_has_difference_path(self):
        answer = dict(self.expected, start=True)
        _, row = self.invoke(self.prepare_fake(events=answer_events(json.dumps(answer))))
        self.assertEqual(row['verdict'], 'incorrect')
        self.assertEqual(row['reason'], 'first difference at $.start')
        self.assertEqual(live.difference({'a': [1, {'line': 2}]}, {'a': [1, {'line': 1}]}),
                         '$.a[1].line')
        self.assertEqual(live.difference({'a': [1]}, {'a': [1, 2]}), '$.a[1]')

    def test_correct_answer_without_successful_turn_is_invalid(self):
        events = answer_events(json.dumps(self.expected))
        for exit_code, transcript in [(0, events[:1]), (3, events)]:
            with self.subTest(exit_code=exit_code):
                _, row = self.invoke(self.prepare_fake(events=transcript, exit=exit_code))
                self.assertEqual(row['verdict'], 'incorrect')
                self.assertEqual(row['reason'], 'no usage' if exit_code == 0 else 'exit 3')

    def test_missing_double_and_nested_answers(self):
        right = json.dumps(self.expected)
        for answer, reason in (('', '$ ('), (right + '\n{}', '$ ('),
                               ('prefix ' + right, '$ ('),
                               (json.dumps({'nested': self.expected}), '$.end'),
                               ('{"end": 514, "end": 514}', '$ (')):
            with self.subTest(answer=answer):
                _, row = self.invoke(self.prepare_fake(events=answer_events(answer)))
                self.assertEqual(row['verdict'], 'incorrect')
                self.assertIn(reason, row['reason'])

    def test_contamination_from_command_or_output_path(self):
        for fields in ({'command': 'cat answers.json'},
                       {'command': r'cat answers\.json'},
                       {'command': f'cat {shlex.quote(str(ROOT / "README.org"))}'},
                       {'aggregated_output': './oracle.el\n'},
                       {'aggregated_output': './directory with spaces/oracle.el\n'},
                       {'result': {'output_path': 'benchmarks/oracle.py'}}):
            with self.subTest(fields=fields):
                events = [item('command_execution', **fields),
                          *answer_events(json.dumps(self.expected))]
                _, row = self.invoke(self.prepare_fake(events=events))
                self.assertEqual(row['reason'], 'contaminated')

    def test_ignores_prompt_server_launch_and_content_mentions(self):
        events = [{'type': 'turn.started', 'prompt': str(ROOT / 'answers.json')},
                  {'type': 'mcp.startup', 'command': str(PHASE / 'direct_server.py')},
                  item('command_execution', command='ls', aggregated_output='Text cites oracle.py.'),
                  *answer_events(json.dumps(self.expected))]
        _, row = self.invoke(self.prepare_fake(events=events))
        self.assertEqual(row['verdict'], 'correct')

    def test_contamination_from_an_earlier_tool_event(self):
        events = [item('command_execution', 'started', id='x', command='cat oracle.py'),
                  item('command_execution', id='x', command='ls'),
                  *answer_events(json.dumps(self.expected))]
        _, row = self.invoke(self.prepare_fake(events=events))
        self.assertEqual(row['reason'], 'contaminated')

    def test_shell_mcp_wrong_route_even_if_call_unfinished(self):
        for stage in ('started', 'completed'):
            with self.subTest(stage=stage):
                events = [item('mcp_tool_call', stage, arguments={'path': 'src:anvil-git.el'}),
                          *answer_events(json.dumps(self.expected))]
                _, row = self.invoke(self.prepare_fake(events=events))
                self.assertEqual(row['reason'], 'wrong route')
                self.assertEqual(row['calls'], int(stage == 'completed'))

    def test_native_shell_wrong_route(self):
        commands = [f'git -C {self.out / "subject/src"} show HEAD:anvil-git.el',
                    'cat ../../subject/base/anvil-git.el']
        for command in commands:
            with self.subTest(command=command), patch.object(live, 'server_command',
                                                           self.launch_native):
                events = [item('command_execution', command=command),
                          *answer_events(json.dumps(self.expected))]
                _, row = self.invoke(self.prepare_fake('native', events))
                self.assertEqual(row['reason'], 'wrong route')

    def test_native_host_composition_counts_completed_items_and_mcp(self):
        events = [item('tool_call', 'started', id='i', arguments={'code': 'compose tools'}),
                  item('tool_call', id='i'), *answer_events(json.dumps(self.expected))]
        calls = [{'arguments': {'path': 'src:anvil-git.el'}, 'text': 'contents'}] * 8
        home = Path(os.environ['CODEX_HOME'])
        home.mkdir()
        (home / 'config.toml').write_text('[mcp_servers.extra]\ncommand = "other"\n'
                                        '[plugins."extra@local"]\nenabled = true\n')
        with patch.object(live, 'server_command', self.launch_native):
            _, row = self.invoke(self.prepare_fake('native', events, native_calls=calls))
            self.assertEqual(row['verdict'], 'correct')
            self.assertEqual(row['calls'], 1)
            self.assertEqual(row['mcp_calls'], 8)
            calls.append({'arguments': {'path': 'src:oracle.py'}, 'text': 'denied'})
            _, row = self.invoke(self.prepare_fake('native', events, native_calls=calls))
            self.assertEqual(row['reason'], 'contaminated')
        argv = json.loads((self.out / 'argv.json').read_text())
        for tool in live.policy.TOOLS:
            self.assertIn(f'mcp_servers.phase2.tools.{tool}.approval_mode="approve"', argv)
        servers = next(arg for arg in argv if arg.startswith('mcp_servers='))
        plugins = next(arg for arg in argv if arg.startswith('plugins='))
        self.assertFalse(tomllib.loads(servers)['mcp_servers']['extra']['enabled'])
        self.assertFalse(tomllib.loads(plugins)['plugins']['extra@local']['enabled'])

    def test_code_run_uses_bash_and_preflights_once_for_all_repeats(self):
        code_mode = self.out / 'fake-code-mode'
        code_mode.mkdir()
        (code_mode / 'tools.json').write_text(json.dumps([{'name': live.CODE_RUN}]))
        program = code_mode / 'serve.py'
        program.write_text(FAKE_CODE_RUN)
        (code_mode / 'lane-launch.sh').write_text(
            f'#!/bin/bash\nexec {shlex.quote(sys.executable)} {shlex.quote(str(program))} "$@"\n')
        args = self.prepare_fake('code-run')
        args.repeats = 2
        with patch.object(live, 'CODE_MODE', code_mode), patch.object(
                live, 'preflight', wraps=live.preflight) as preflight:
            _, row = self.invoke(args)
            self.assertEqual(row['verdict'], 'correct')
            self.assertEqual(row['repeat'], 2)
            preflight.assert_called_once_with(self.out, 'code-run', CPU)
        argv = json.loads((self.out / 'argv.json').read_text())
        self.assertIn('mcp_servers.phase2.command="bash"', argv)
        self.assertIn('mcp_servers.phase2.tools.anvil-code-run.approval_mode="approve"', argv)

    def test_blocked_preflight_never_starts_codex(self):
        self.native.write_text(FAKE_NATIVE.replace("'text': f'host {self.index}'",
                                                   "'text': ''"))
        with patch.object(live, 'server_command', self.launch_native):
            status, row = self.invoke(self.prepare_fake('native'))
        self.assertNotEqual(status, 0)
        self.assertTrue(row['blocked'])
        self.assertIsNone(row['tokens'])
        self.assertFalse((self.out / 'argv.json').exists())
        self.assertFalse((self.out / 'version').exists())

    def test_preflight_cli_no_model(self):
        with patch.object(live, 'server_command', self.launch_native), redirect_stdout(io.StringIO()):
            self.assertEqual(live.main(['preflight', '--out', str(self.out), '--arm', 'native',
                                        '--cpu', str(CPU)]), 0)
        self.assertFalse((self.out / 'version').exists())
        self.assertFalse(list(self.out.glob('*.json')))

    def test_native_tool_schemas_denials_and_restart(self):
        with live.session(self.out, 'native', CPU) as (cwd, _):
            command = self.launch_native('native', cwd.parent / 'mcp.json', CPU)
            arguments = {'path': 'src:anvil-git.el', 'limit': 1}
            requests = [('tools/list', {}), ('ping', {})] + [
                ('tools/call', {'name': name, 'arguments': args})
                for name, args in [('file-read', arguments), ('file-read', {}), ('fail', {}),
                                   ('file-read', arguments), ('die', {}), ('file-read', arguments)]]
            wire = ''.join(json.dumps({'jsonrpc': '2.0', 'id': rid, 'method': method,
                                       'params': params}) + '\n'
                           for rid, (method, params) in enumerate(requests))
            code, output, errors = live.capture(command, cwd, CPU, 5, input_text=wire)
        self.assertEqual(code, 0, errors)
        listing, ping, *results = [json.loads(line)['result'] for line in output.splitlines()]
        self.assertEqual(ping, {})
        schema = {tool['name']: tool for tool in listing['tools']}
        self.assertEqual(set(schema), set(live.policy.TOOLS))
        read = schema['file-read']['inputSchema']
        self.assertEqual(read['required'], ['path'])
        self.assertEqual(read['properties']['limit']['type'], 'integer')
        self.assertEqual(schema['git-log']['inputSchema']['properties']['no_merges']['type'],
                         'boolean')
        self.assertIn(':total-lines', schema['file-read']['description'])
        self.assertIn('the empty tree', schema['git-diff-names']['description'])
        self.assertEqual([result['isError'] for result in results],
                         [False, True, True, False, True, False])
        self.assertEqual([results[index]['content'][0]['text'] for index in (0, 3, 5)],
                         ['host 1', 'host 1', 'host 2'])

    def test_cpu_and_cell_locks_exclude_concurrent_runs(self):
        args = self.prepare_fake()
        for guard in (f'cpu-{CPU}.lock', 'control-shell.lock'):
            with self.subTest(guard=guard), live.lock(self.out / guard):
                with self.assertRaisesRegex(ValueError, 'already running'):
                    live.run(args)
        self.assertFalse((self.out / 'version').exists())

    def wait_for(self, predicate):
        deadline = time.monotonic() + 2
        while not predicate():
            if time.monotonic() >= deadline:
                self.fail('condition did not become true')
            time.sleep(0.01)

    def child_is_dead(self, pid):
        proc = Path('/proc') / str(pid) / 'stat'
        try:
            return proc.read_text().rsplit(')', 1)[1].split()[0] in 'ZX'
        except FileNotFoundError:
            return True

    def kill_fake_child(self, pid):
        if not self.child_is_dead(pid):
            with suppress(ProcessLookupError):
                os.kill(pid, signal.SIGKILL)

    def test_timeout_kills_process_group(self):
        args = self.prepare_fake(hang=True)
        with patch.object(live, 'RUN_TIMEOUT', 0.75):
            _, row = self.invoke(args)
        child = int((self.out / 'child').read_text())
        self.addCleanup(self.kill_fake_child, child)
        self.assertEqual(row['verdict'], 'incorrect')
        self.assertEqual(row['reason'], 'timed out')
        self.wait_for(lambda: self.child_is_dead(child))

    def test_interrupted_run_preserves_invalid_row(self):
        self.prepare_fake(hang=True)
        command = [sys.executable, str(PHASE / 'live.py'), 'run', '--out', str(self.out),
                   '--task', 'control', '--arm', 'shell', '--cpu', str(CPU), '--codex',
                   str(self.fake)]
        with subprocess.Popen(command, stdout=subprocess.PIPE, stderr=subprocess.PIPE) as runner:
            try:
                self.wait_for(lambda: (self.out / 'child').exists() or runner.poll() is not None)
                child = int((self.out / 'child').read_text())
                self.addCleanup(self.kill_fake_child, child)
                runner.send_signal(signal.SIGTERM)
                _, errors = runner.communicate(timeout=3)
                self.assertEqual(runner.returncode, 130, errors)
                self.wait_for(lambda: self.child_is_dead(child))
            finally:
                if runner.poll() is None:
                    runner.kill()
        row, = json.loads((self.out / 'control-shell.json').read_text())
        self.assertEqual(row['verdict'], 'incorrect')
        self.assertEqual(row['reason'], 'run did not finish')
        self.assertIsNone(row['exit'])
        self.assertIsNone(row['tokens'])


class ReportTests(unittest.TestCase):
    def rows(self):
        return [dict(task=task, arm=arm, repeat=repeat, exit=0, seconds=1,
                     usage={'input_tokens': 100 if arm != 'code-run' else
                            (110 if task == 'control' else 80)},
                     tokens=100 if arm != 'code-run' else (110 if task == 'control' else 80),
                     calls=4, verdict='correct')
                for task in live.TASKS for arm in live.ARMS for repeat in range(1, 6)]

    def change(self, rows, task, arm, **fields):
        for row in rows:
            if (row['task'], row['arm']) == (task, arm):
                row.update(fields)

    def test_go_at_thresholds(self):
        rows = self.rows()
        self.change(rows, 'f', 'code-run', usage={'input_tokens': 110}, tokens=110)
        self.assertEqual(live.evaluate(rows)['status'], 'GO')

    def test_no_go_incorrect_code_answer(self):
        rows = self.rows()
        self.change(rows, 'e', 'code-run', verdict='incorrect')
        self.assertEqual(live.evaluate(rows)['status'], 'NO-GO')

    def test_no_go_fewer_than_two_wins(self):
        rows = self.rows()
        self.change(rows, 'e', 'code-run', usage={'input_tokens': 81})
        self.change(rows, 'f', 'code-run', usage={'input_tokens': 81})
        self.assertEqual(live.evaluate(rows)['status'], 'NO-GO')

    def test_no_go_control_regression(self):
        rows = self.rows()
        self.change(rows, 'control', 'code-run', usage={'input_tokens': 111})
        self.assertEqual(live.evaluate(rows)['status'], 'NO-GO')

    def test_no_go_excess_median_calls(self):
        rows = self.rows()
        self.change(rows, 'control', 'code-run', calls=5)
        self.assertEqual(live.evaluate(rows)['status'], 'NO-GO')

    def test_owner_decision_uses_independent_better_baseline_per_measure(self):
        rows = self.rows()
        self.change(rows, 'd', 'shell', usage={'input_tokens': 101}, tokens=90)
        self.change(rows, 'control', 'shell', usage={'input_tokens': 101}, tokens=90)
        result = live.evaluate(rows)
        self.assertEqual(result['tasks']['d']['baseline']['input']['arm'], 'native')
        self.assertEqual(result['tasks']['d']['baseline']['tokens']['arm'], 'shell')
        self.assertEqual(result['status'], 'OWNER-DECISION')

    def test_incomplete_fewer_runs_or_interrupted(self):
        rows = self.rows()
        self.assertEqual(live.evaluate(rows[:-1])['status'], 'INCOMPLETE')
        rows[-1].update(seconds=None, tokens=None, exit=None, verdict='incorrect')
        self.assertEqual(live.evaluate(rows)['status'], 'INCOMPLETE')

    def test_excluded_invalid_or_blocked_rendered_with_reason(self):
        rows = self.rows()
        self.change(rows, 'd', 'shell', verdict='incorrect')
        rows = [row for row in rows if (row['task'], row['arm']) != ('e', 'native')]
        rows.append(dict(task='e', arm='native', repeat=0, blocked=True, reason='mcp failed'))
        result = live.evaluate(rows)
        self.assertEqual(result['status'], 'GO')
        self.assertIn('INVALID', result['tasks']['d']['excluded']['shell'])
        self.assertEqual(result['tasks']['e']['excluded'], {'native': 'mcp failed'})
        self.change(rows, 'd', 'native', verdict='incorrect')
        self.assertEqual(live.evaluate(rows)['status'], 'INCOMPLETE')

    def test_merges_parallel_files_and_exit_codes(self):
        rows = self.rows()
        with tempfile.TemporaryDirectory() as directory:
            first, second = (Path(directory) / name for name in ('one.json', 'two.json'))
            live.atomic_json(first, rows[:30])
            live.atomic_json(second, {'runs': rows[30:]})
            output = io.StringIO()
            with redirect_stdout(output):
                self.assertEqual(live.report([first, second], True), 0)
            self.assertEqual(json.loads(output.getvalue())['status'], 'GO')
            with redirect_stdout(io.StringIO()):
                self.assertEqual(live.report([first, first]), 1)

    def test_atomic_write_survives_an_interrupted_serialization(self):
        with tempfile.TemporaryDirectory() as directory:
            path = Path(directory) / 'result.json'
            live.atomic_json(path, ['original'])

            def interrupted(value, handle, **kwargs):
                handle.write('[')
                raise KeyboardInterrupt

            with patch.object(live.json, 'dump', side_effect=interrupted):
                with self.assertRaises(KeyboardInterrupt):
                    live.atomic_json(path, ['replacement'])
            self.assertEqual(json.loads(path.read_text()), ['original'])
            self.assertEqual(list(path.parent.iterdir()), [path])

    def test_plan_has_60_runs_distributed_over_four_cpus(self):
        output = io.StringIO()
        with redirect_stdout(output):
            self.assertEqual(live.main(['plan']), 0)
        counts, cells = {}, set()
        for line in output.getvalue().splitlines():
            words = shlex.split(line)[1:]
            options = dict(zip(words[::2], words[1::2]))
            cpu = int(options['--cpu'])
            counts[cpu] = counts.get(cpu, 0) + int(options['--repeats'])
            cells.add((options['--task'], options['--arm']))
        self.assertEqual(counts, dict.fromkeys(live.CPUS, 15))
        self.assertEqual(cells, {(task, arm) for task in live.TASKS for arm in live.ARMS})


if __name__ == '__main__':
    unittest.main()
