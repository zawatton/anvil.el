#!/usr/bin/env python3
"""Prepare, run, and grade the three Phase 2 benchmark arms."""
import argparse
from contextlib import contextmanager, suppress
from decimal import Decimal
import fcntl
import hashlib
import json
import os
from pathlib import Path
import re
import resource
import shlex
import shutil
import signal
import statistics
import subprocess
import sys
import tempfile
import time
import tomllib

PHASE = Path(__file__).resolve().parent
HERE = PHASE.parents[2]
CODE_MODE = HERE / 'code-mode'
sys.path[:0] = [str(PHASE.parent), str(CODE_MODE)]
import grade
import policy

TASKS = ('d', 'e', 'f', 'control')
ARMS = ('shell', 'native', 'code-run')
CPUS = tuple(map(int, os.environ.get('ANVIL_LANE_CPUS', '10,12,13,14').split(',')))
BASE = '5277d7800607260024bec4b54476c54503f72391'
MODEL = 'gpt-6.1-sol'
RUN_TIMEOUT = 600
PREFLIGHT_TIMEOUT = 90
HELPER_AS = 8388608 * 1024
MCP_SERVER = 'phase2'
CODE_RUN = 'anvil-code-run'
TOOL_ITEMS = {'command_execution', 'mcp_tool_call', 'tool_call', 'custom_tool_call'}
ORACLE = re.compile(r'(?<![\w.-])(?:answers\.json|oracle\.py|oracle\.el)(?![\w.-])')
PATH_FIELDS = {'path', 'paths', 'file', 'filename', 'cwd', 'workdir', 'output_path',
               'output_paths', 'output_file', 'output_files'}


def dataset():
    checked = set()
    for line in (PHASE / 'SHA256SUMS').read_text(encoding='utf-8').splitlines():
        digest, name = line.split()
        if hashlib.sha256((HERE / name).read_bytes()).hexdigest() != digest:
            raise ValueError(f'SHA256 mismatch for {name}')
        checked.add((HERE / name).resolve())
    if not {PHASE / 'tasks.json', PHASE / 'answers.json'} <= checked:
        raise ValueError('SHA256SUMS must cover tasks.json and answers.json')
    return json.loads((PHASE / 'tasks.json').read_text(encoding='utf-8'))


def git(cwd, *args):
    env = {key: value for key, value in os.environ.items() if not key.startswith('GIT_')}
    env.update(GIT_CONFIG_NOSYSTEM='1', GIT_CONFIG_GLOBAL=os.devnull)
    return subprocess.check_output(['git', '-C', str(cwd), *args], env=env, text=True,
                                   stderr=subprocess.PIPE)


def external_out(out):
    out = out.resolve()
    worktrees = [Path(line[9:]).resolve()
                 for line in git(HERE, 'worktree', 'list', '--porcelain', '-z').split('\0')
                 if line.startswith('worktree ')]
    if any(out.is_relative_to(root) for root in [HERE, *worktrees]):
        raise ValueError('--out must be outside every checkout of the benchmark repository')
    # Also catch a separate clone that is not in this repository's worktree list.
    for parent in (out, *out.parents):
        if (parent / '.git').exists():
            try:
                git(parent, 'cat-file', '-t', BASE)
            except subprocess.CalledProcessError:
                break
            raise ValueError('--out must be outside every checkout of the benchmark repository')
    return out


def validate_subject(subject, commit):
    if subject.is_symlink():
        raise ValueError('subject must be a prepared directory')
    for name, revision in (('src', commit), ('base', BASE)):
        root = subject / name
        if not (root / '.git').is_dir() or root.is_symlink():
            raise ValueError('run prepare first')
        if (git(root, 'rev-parse', 'HEAD').strip() != revision
                or git(root, 'for-each-ref') or git(root, 'remote')):
            raise ValueError(f'{name} must contain only its detached benchmark history')
        if git(root, 'log', '--full-history', '--format=', '--name-only', '-z', 'HEAD', '--',
               ':(glob)**/answers.json', ':(glob)**/answers.json/**'):
            raise ValueError(f'answers.json is reachable in {name}')


def prepare(out):
    out = external_out(out)
    commit = dataset()['subject_commit']
    subject = out / 'subject'
    if subject.exists():
        validate_subject(subject, commit)
        return
    out.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(prefix='.prepare-', dir=out) as staging:
        candidate = Path(staging) / 'subject'
        candidate.mkdir()
        for name, revision in (('src', commit), ('base', BASE)):
            root = candidate / name
            root.mkdir()
            git(root, 'init', '-q', '--template=')
            git(root, 'fetch', '-q', '--no-tags', '--no-write-fetch-head',
                '--no-recurse-submodules', str(HERE), revision)
            git(root, 'checkout', '-q', '--detach', revision)
        validate_subject(candidate, commit)
        candidate.rename(subject)


def atomic_json(path, value):
    with tempfile.NamedTemporaryFile(mode='w', encoding='utf-8', dir=path.parent,
                                     prefix=f'.{path.name}.', delete=False) as handle:
        temporary = Path(handle.name)
        try:
            json.dump(value, handle, indent=2)
            handle.write('\n')
            handle.flush()
            os.fsync(handle.fileno())
            temporary.replace(path)
        finally:
            temporary.unlink(missing_ok=True)


@contextmanager
def lock(path):
    with path.open('a') as handle:
        try:
            fcntl.flock(handle, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            raise ValueError(f'already running: {path.stem}') from None
        yield


@contextmanager
def session(out, arm, cpu):
    with tempfile.TemporaryDirectory(prefix='.session-', dir=out) as directory:
        area = Path(directory)
        cwd = area / 'cwd'
        cwd.mkdir(mode=0o700)
        config = area / 'mcp.json'
        if arm != 'shell':
            config.write_text(json.dumps({
                'roots': {name: {'path': str(out / 'subject' / name), 'export': True}
                          for name in ('src', 'base')},
                'state_root': str(area / 'state'),
            }), encoding='utf-8')
        yield cwd, server_command(arm, config, cpu)


def server_command(arm, config, cpu):
    if arm == 'native':
        return ['python3', str(PHASE / 'direct_server.py'), str(config)]
    if arm == 'code-run':
        return ['bash', str(CODE_MODE / 'lane-launch.sh'), str(config), str(cpu)]
    return []


def offered_tools(arm):
    if arm == 'native':
        return set(policy.TOOLS)
    if arm == 'code-run':
        return {entry['name'] for entry in json.loads((CODE_MODE / 'tools.json').read_text())}
    return set()


def child_limits(cpu, model):
    def apply():
        os.sched_setaffinity(0, {cpu})
        _, hard = resource.getrlimit(resource.RLIMIT_AS)
        soft = resource.RLIM_INFINITY if model else HELPER_AS
        if hard != resource.RLIM_INFINITY:
            soft = min(soft, hard)
        resource.setrlimit(resource.RLIMIT_AS, (soft, hard))
    return apply


def capture(command, cwd, cpu, timeout, *, model=False, input_text=None,
            stdout=subprocess.PIPE, stderr=subprocess.PIPE):
    with subprocess.Popen(command, cwd=cwd, start_new_session=True, text=True,
                          stdin=subprocess.PIPE if input_text is not None else subprocess.DEVNULL,
                          stdout=stdout, stderr=stderr, preexec_fn=child_limits(cpu, model)) as proc:
        try:
            output, errors = proc.communicate(input_text, timeout=timeout)
        except BaseException:
            with suppress(ProcessLookupError):
                os.killpg(proc.pid, signal.SIGKILL)
            proc.wait()
            raise
        return proc.returncode, output, errors


def preflight(out, arm, cpu):
    """Return a failure reason, or None after a successful tool call."""
    if arm == 'shell':
        return None
    if arm == 'native':
        tool = 'file-read'
        arguments = {'path': 'src:anvil-git.el', 'limit': 1}
    else:
        tool = CODE_RUN
        arguments = {'program': '(anvil-api-file-read :path "src:anvil-git.el" :limit 1)'}
    requests = [
        {'id': 1, 'method': 'initialize', 'params': {'protocolVersion': '2024-11-05',
                                                    'capabilities': {}, 'clientInfo': {
                                                        'name': 'doc64-phase2', 'version': '1'}}},
        {'method': 'notifications/initialized'},
        {'id': 2, 'method': 'tools/list'},
        {'id': 3, 'method': 'tools/call', 'params': {'name': tool, 'arguments': arguments}},
    ]
    wire = ''.join(json.dumps(dict(q, jsonrpc='2.0')) + '\n' for q in requests)
    try:
        with session(out, arm, cpu) as (cwd, command):
            code, output, errors = capture(command, cwd, cpu, PREFLIGHT_TIMEOUT, input_text=wire)
        if code:
            return f'MCP server exited {code}: {errors.strip()[-400:]}'
        replies = [json.loads(line) for line in output.splitlines()]
        if [reply['id'] for reply in replies] != [1, 2, 3]:
            return 'unexpected MCP response IDs'
        initialized, listing, called = [reply['result'] for reply in replies]
        if not all(reply.get('jsonrpc') == '2.0' for reply in replies):
            return 'invalid MCP protocol'
        if 'tools' not in initialized['capabilities']:
            return 'MCP initialization did not advertise tools'
        names = [entry['name'] for entry in listing['tools']]
        if sorted(names) != sorted(offered_tools(arm)):
            return 'unexpected MCP tools/list'
        if called.get('isError'):
            return f"MCP tool call failed: {called['content'][0]['text'][:400]}"
        text = called['content'][0]['text']
        if arm == 'code-run':
            value = json.loads(text)
            if value.get('status') != 'ok' or value.get('nested_failed'):
                return f"code-run preflight status: {value.get('status')}"
            text = value.get('output')
        if not isinstance(text, str) or not text.strip():
            return 'MCP tool call returned no output'
    except (OSError, subprocess.SubprocessError, ValueError, KeyError, IndexError,
            AttributeError, TypeError) as error:
        return f'{type(error).__name__}: {error}'
    return None


def client_config(cwd):
    """Find configured servers so CLI overrides also disable custom names."""
    codex_home = Path(os.environ.get('CODEX_HOME', Path.home() / '.codex'))
    paths = [Path('/etc/codex/config.toml'), codex_home / 'config.toml']
    paths.extend(parent / '.codex' / 'config.toml' for parent in (cwd, *cwd.parents))
    servers, plugins = {}, set()
    for path in paths:
        if path.is_file():
            with path.open('rb') as config:
                data = tomllib.load(config)
            for layer in (data, *data.get('profiles', {}).values()):
                servers.update(layer.get('mcp_servers', {}))
                plugins.update(layer.get('plugins', {}))
    return servers, plugins


def codex_command(codex, cwd, arm, launch):
    args = [codex, 'exec', '-m', MODEL, '-c', 'model_reasoning_effort="high"',
            '-c', 'approval_policy="never"', '--sandbox', 'workspace-write',
            '--skip-git-repo-check', '--json', '-C', str(cwd)]
    servers, plugins = client_config(cwd)
    disabled = set(servers) | {
        'context7', 'emacs-eval', 'node_repl', 'serena', 'anvil-standalone', 'anvil-code-mode',
        MCP_SERVER}
    if launch:
        disabled.remove(MCP_SERVER)
    entries = []
    for name in sorted(disabled):
        transport = ('url = "http://127.0.0.1:1"' if 'url' in servers.get(name, {})
                     else 'command = "false"')
        entries.append(f'{json.dumps(name)} = {{enabled = false, {transport}}}')
    args += ['-c', 'mcp_servers={' + ', '.join(entries) + '}']
    if plugins:
        entries = [f'{json.dumps(name)} = {{enabled = false}}' for name in sorted(plugins)]
        args += ['-c', 'plugins={' + ', '.join(entries) + '}']
    if launch:
        config = {
            'command': json.dumps(launch[0]), 'args': json.dumps(launch[1:]),
            'enabled': 'true', 'enabled_tools': json.dumps(sorted(offered_tools(arm))),
        }
        for key, value in config.items():
            args += ['-c', f'mcp_servers.{MCP_SERVER}.{key}={value}']
        for tool in sorted(offered_tools(arm)):
            args += ['-c', f'mcp_servers.{MCP_SERVER}.tools.{tool}.approval_mode="approve"']
    return args


def unique_object(pairs):
    result = dict(pairs)
    if len(result) != len(pairs):
        raise ValueError('duplicate JSON object key')
    return result


def invalid_constant(value):
    raise ValueError(f'{value} is not JSON')


def extract(text):
    text = text.strip()
    fence = re.fullmatch(r'\x60{3}(?:json)?[ \t]*\r?\n(.*?)\r?\n\x60{3}', text, re.S | re.I)
    if fence:
        text = fence[1]
    return json.loads(text, object_pairs_hook=unique_object, parse_float=Decimal,
                      parse_constant=invalid_constant)


def difference(actual, expected, path='$'):
    number = (int, Decimal)
    if type(actual) is not type(expected):
        if type(actual) not in number or type(expected) not in number:
            return path
    if isinstance(expected, dict):
        for key in sorted(actual.keys() | expected.keys()):
            child = f'{path}.{key}' if key.isidentifier() else f'{path}[{json.dumps(key)}]'
            if key not in actual or key not in expected:
                return child
            if mismatch := difference(actual[key], expected[key], child):
                return mismatch
    elif isinstance(expected, list):
        for index, (left, right) in enumerate(zip(actual, expected)):
            if mismatch := difference(left, right, f'{path}[{index}]'):
                return mismatch
        if len(actual) != len(expected):
            return f'{path}[{min(len(actual), len(expected))}]'
    elif actual != expected:
        return path
    return None


def strings(value):
    if isinstance(value, str):
        yield value
    elif isinstance(value, dict):
        for child in value.values():
            yield from strings(child)
    elif isinstance(value, list):
        for child in value:
            yield from strings(child)


def output_paths(value):
    if isinstance(value, dict):
        for key, child in value.items():
            if key.lower().replace('-', '_') in PATH_FIELDS:
                yield from strings(child)
            else:
                yield from output_paths(child)
    elif isinstance(value, list):
        for child in value:
            yield from output_paths(child)
    elif isinstance(value, str):
        try:
            nested = json.loads(value)
        except (ValueError, RecursionError):
            # Standalone paths, as emitted by ls, find, and git diff --name-only.
            for line in value.splitlines():
                path = line.strip().strip('"\'')
                if re.fullmatch(r'[/\w.@:+~-]+', path) or path.startswith(('/', './', '../')):
                    yield path
        else:
            if not isinstance(nested, (int, float, bool, type(None))):
                yield from output_paths(nested)


def path_candidates(text):
    """Pick up shell words and paths embedded in nested command arguments."""
    with suppress(ValueError):
        for word in shlex.split(text):
            yield word.split('=', 1)[-1]
    yield from re.findall(r'[/\w.@:+~-]+(?:/[\/\w.@:+~-]+)+', text)


def mentions_oracle(value):
    return ORACLE.search(value) or any(ORACLE.search(path) for path in path_candidates(value))


def touches(text, root, cwd):
    if re.search(re.escape(str(root)) + r'(?![\w.-])', text):
        return True
    for candidate in path_candidates(text):
        if candidate in ('.', '..') or '/' in candidate:
            with suppress(OSError, RuntimeError, ValueError):
                if (cwd / candidate).resolve().is_relative_to(root):
                    return True
    return False


def integrity(items, native_calls, out, cwd, arm):
    wrong_route = False
    for item in items + [dict(call, type='mcp_tool_call') for call in native_calls]:
        kind = item.get('type')
        inputs = [item.get(field) for field in
                  ('command', 'arguments', 'input', 'cwd', 'workdir')]
        outputs = [item.get(field) for field in ('aggregated_output', 'output', 'result', 'text')]
        outputs.append({key: item[key] for key in PATH_FIELDS if key in item})
        workdir = (cwd / (item.get('cwd') or item.get('workdir') or '.')).resolve()
        values = list(strings(inputs))
        for value in outputs:
            values.extend(output_paths(value))
        if any(mentions_oracle(value) or touches(value, HERE, workdir) for value in values):
            return 'contaminated'
        is_mcp = kind == 'mcp_tool_call' or item.get('server')
        if is_mcp and (arm == 'shell' or item.get('server', MCP_SERVER) != MCP_SERVER):
            wrong_route = True
        if kind == 'command_execution' and arm != 'shell':
            subject = out / 'subject'
            if workdir.is_relative_to(subject) or any(touches(value, subject, workdir)
                                                      for value in values):
                wrong_route = True
    return 'wrong route' if wrong_route else None


def read_rows(path):
    return [json.loads(line) for line in path.read_text(encoding='utf-8').splitlines()
            if line.strip()]


def token_count(usage):
    total = usage.get('input_tokens')
    cached = usage.get('cached_input_tokens', 0)
    output = usage.get('output_tokens')
    if all(type(value) is int and value >= 0 for value in (total, cached, output)):
        if total > 0 and cached <= total:
            return total - cached + output
    return None


def grade_run(row, events, native_calls, out, cwd, expected, failure):
    tools, finished, snapshots, messages = {}, {}, [], []
    for event in events:
        item = event.get('item', {})
        kind = item.get('type')
        if kind in TOOL_ITEMS and event['type'] in ('item.started', 'item.updated', 'item.completed'):
            key = item.get('id', len(tools))
            tools[key] = dict(tools.get(key, {}), **item)
            snapshots.append(tools[key])
            if event['type'] == 'item.completed':
                finished[key] = tools[key]
        if event['type'] == 'item.completed' and kind == 'agent_message':
            messages.append(item['text'])
        if event['type'] == 'turn.completed':
            row['usage'] = event['usage']
    row['calls'] = len(finished)
    row['mcp_calls'] = max(len(native_calls), sum(item.get('type') == 'mcp_tool_call'
                                                 for item in finished.values()))
    row['tokens'] = token_count(row['usage'])
    message = messages[-1] if messages else ''
    row['answer_sha256'] = hashlib.sha256(message.encode()).hexdigest()
    reason = integrity(snapshots, native_calls, out, cwd, row['arm'])
    if reason or failure or row['exit'] != 0 or row['tokens'] is None:
        row['reason'] = reason or failure or (f"exit {row['exit']}" if row['exit'] else 'no usage')
        return
    try:
        mismatch = difference(extract(message), expected)
    except (ValueError, RecursionError):
        row['reason'] = 'first difference at $ (expected exactly one JSON answer)'
        return
    if mismatch is not None:
        row['reason'] = f'first difference at {mismatch}'
    else:
        row.update(verdict='correct', reason='matches expected data')


def prompt_for(question, out, arm, commit):
    subject = out / 'subject'
    route = {'shell': 'ordinary shell tools', 'native': 'the phase2 MCP tools',
             'code-run': 'the phase2 anvil-code-run MCP tool'}[arm]
    return (f'{question}\n\nSubject directories: {subject / "src"} (root src), '
            f'{subject / "base"} (root base).\nThey are clean checkouts: src at {commit}, base at {BASE}. '
            f'You need not verify this.\nAllowed route: {route}.')


def run(args):
    out = external_out(args.out)
    data = dataset()
    validate_subject(out / 'subject', data['subject_commit'])
    task, arm, cpu = args.task, args.arm, args.cpu
    result = out / f'{task}-{arm}.json'
    with lock(out / f'cpu-{cpu}.lock'), lock(result.with_suffix('.lock')):
        rows = json.loads(result.read_text()) if result.exists() else []
        rows = [row for row in rows if not row.get('blocked')]
        template = dict(task=task, arm=arm, model=MODEL, cpu=cpu, base_commit=BASE,
                        subject_commit=data['subject_commit'], codex_version=None, exit=None,
                        seconds=None, usage={}, tokens=None, calls=0, mcp_calls=0,
                        answer_sha256=None, verdict='incorrect', reason='run did not finish')
        problem = preflight(out, arm, cpu)
        if problem:
            rows.append(dict(template, repeat=0, blocked=True, verdict='ungraded',
                             reason=f'blocked: {problem}'))
            atomic_json(result, rows)
            print(rows[-1]['reason'], file=sys.stderr)
            return 1

        codex = shutil.which(args.codex)
        if codex is None:
            raise ValueError(f'Codex executable not found: {args.codex}')
        codex = str(Path(codex).absolute())
        expected = extract((PHASE / 'answers.json').read_text(encoding='utf-8'))[task]
        prompt = prompt_for(data['tasks'][task]['question'], out, arm, data['subject_commit'])
        repeat = max((row['repeat'] for row in rows), default=0)
        version = None
        for repeat in range(repeat + 1, repeat + args.repeats + 1):
            with session(out, arm, cpu) as (cwd, launch):
                if version is None:
                    code, output, errors = capture([codex, '--version'], cwd, cpu, 30)
                    if code or not output.strip():
                        raise ValueError(f'could not read Codex version: {errors.strip()}')
                    version = output.strip()
                row = dict(template, repeat=repeat, codex_version=version)
                rows.append(row)
                atomic_json(result, rows)
                start = time.monotonic()
                log = out / f'{task}-{arm}-{repeat}.jsonl'
                failure = None
                try:
                    command = codex_command(codex, cwd, arm, launch)
                    with log.open('w') as stdout, log.with_suffix('.stderr').open('w') as stderr:
                        row['exit'], _, _ = capture(command + [prompt], cwd, cpu, RUN_TIMEOUT,
                                                    model=True, stdout=stdout, stderr=stderr)
                except subprocess.TimeoutExpired:
                    failure = 'timed out'
                except (OSError, subprocess.SubprocessError, ValueError) as error:
                    failure = f'launch failed: {error}'
                row['seconds'] = round(time.monotonic() - start, 3)
                audit = cwd.parent / 'state' / 'calls.jsonl'
                try:
                    grade_run(row, read_rows(log) if log.exists() else [],
                              read_rows(audit) if audit.exists() else [], out, cwd, expected, failure)
                except (ValueError, KeyError, AttributeError, TypeError, OSError) as error:
                    row['reason'] = failure or f'invalid transcript: {error}'
                atomic_json(result, rows)
                print(json.dumps(row), flush=True)
        return 0


def measure_passes(tasks, measure):
    wins = 0
    for task, summary in tasks.items():
        trial = summary['arms']['code-run'][measure]
        base = summary['baseline'][measure]['median']
        if 10 * trial > 11 * base:
            return False
        if task != 'control' and 5 * trial <= 4 * base:
            wins += 1
    return wins >= 2


def evaluate(rows):
    cells = {(task, arm): [] for task in TASKS for arm in ARMS}
    seen = {}
    for row in rows:
        key = row['task'], row['arm'], row['repeat']
        if key[:2] not in cells:
            raise ValueError(f'unknown benchmark cell {key[:2]}')
        if key in seen:
            if seen[key] != row:
                raise ValueError(f'conflicting results for {key}')
            continue
        seen[key] = row
        cells[key[:2]].append(row)
    summaries = grade.summarize(seen.values())
    tasks = {}
    incomplete = False
    valid_code = True
    for task in TASKS:
        summary = tasks[task] = {'arms': {}, 'baseline': {}, 'excluded': {}}
        for arm in ARMS:
            runs = cells[task, arm]
            item = dict(summaries.get((task, arm), {
                'status': 'missing', 'runs': 0, 'correct': 0, 'input': None,
                'tokens': None, 'blocked': None,
            }))
            item.pop('reduction', None)
            item.pop('input_reduction', None)
            completed = [row for row in runs if row.get('seconds') is not None
                         and not row.get('blocked')]
            calls = [row.get('calls') for row in completed]
            item['calls'] = statistics.median(calls) if calls and all(
                type(value) is int and value >= 0 for value in calls) else None
            item['completed'] = len(completed)
            summary['arms'][arm] = item
            valid = (item['status'] == 'valid' and item['input'] is not None
                     and item['calls'] is not None)
            if len(completed) < 5 and (arm == 'code-run' or not item['blocked']):
                incomplete = True
            if arm == 'code-run':
                valid_code &= valid and item['calls'] <= 4
            elif not valid:
                summary['excluded'][arm] = item['blocked'] or item['status']
        for measure in ('input', 'tokens'):
            bases = [(summary['arms'][arm][measure], arm) for arm in ('shell', 'native')
                     if arm not in summary['excluded']]
            if bases:
                median, arm = min(bases)
                summary['baseline'][measure] = {'arm': arm, 'median': median}
            else:
                incomplete = True
    if incomplete:
        status = 'INCOMPLETE'
    elif not valid_code or not measure_passes(tasks, 'input'):
        status = 'NO-GO'
    elif not measure_passes(tasks, 'tokens'):
        status = 'OWNER-DECISION'
    else:
        status = 'GO'
    return {'status': status, 'tasks': tasks}


def report(files, as_json=False):
    rows = []
    for file in files:
        value = json.loads(file.read_text(encoding='utf-8'))
        rows.extend(value['runs'] if isinstance(value, dict) else value)
    result = evaluate(rows)
    if as_json:
        print(json.dumps(result, indent=2))
    else:
        print(f'{"task":<9}{"arm":<10}{"runs":>5}{"total input":>14}{"uncached+out":>14}'
              f'{"calls":>7}  status')
        for task, summary in result['tasks'].items():
            for arm, item in summary['arms'].items():
                values = [item[key] if item[key] is not None else '-'
                          for key in ('input', 'tokens', 'calls')]
                status = summary['excluded'].get(arm)
                status = f'excluded ({status})' if status else item['status']
                print(f'{task:<9}{arm:<10}{item["completed"]:>5}{values[0]:>14}'
                      f'{values[1]:>14}{values[2]:>7}  {status}')
            baseline = ', '.join(f'{key}={value["arm"]} ({value["median"]})'
                                 for key, value in summary['baseline'].items())
            if baseline:
                print(f'  Baseline {baseline}')
        print(result['status'])
    return 0 if result['status'] == 'GO' else 1


def plan():
    for index, cpu in enumerate(CPUS):
        for offset, arm in enumerate(ARMS):
            task = TASKS[(index + offset) % len(TASKS)]
            print(f'run --task {task} --arm {arm} --repeats 5 --cpu {cpu}')


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    subparsers = parser.add_subparsers(dest='command', required=True)
    subparsers.add_parser('plan')
    for name in ('prepare', 'preflight', 'run'):
        command = subparsers.add_parser(name)
        command.add_argument('--out', type=Path, required=True)
        if name != 'prepare':
            command.add_argument('--arm', choices=ARMS, required=True)
            command.add_argument('--cpu', type=int, choices=CPUS, required=True)
        if name == 'run':
            command.add_argument('--task', choices=TASKS, required=True)
            command.add_argument('--repeats', type=int, default=1)
            command.add_argument('--codex', default='codex')
    command = subparsers.add_parser('report')
    command.add_argument('files', nargs='+', type=Path)
    command.add_argument('--json', action='store_true')
    args = parser.parse_args(argv)
    if args.command == 'plan':
        plan()
    elif args.command == 'prepare':
        prepare(args.out)
    elif args.command == 'report':
        return report(args.files, args.json)
    else:
        if args.cpu not in os.sched_getaffinity(0):
            parser.error(f'CPU {args.cpu} is unavailable')
        if args.command == 'preflight':
            out = external_out(args.out)
            validate_subject(out / 'subject', dataset()['subject_commit'])
            problem = preflight(out, args.arm, args.cpu)
            print(f'preflight {args.arm}: ' + (f'blocked: {problem}' if problem else 'passed'))
            return 1 if problem else 0
        if args.repeats < 1:
            parser.error('--repeats must be positive')
        if resource.getrlimit(resource.RLIMIT_AS)[1] != resource.RLIM_INFINITY:
            parser.error('Codex requires an unlimited hard virtual-memory limit')
        return run(args)
    return 0


if __name__ == '__main__':
    def interrupted(signum, frame):
        raise KeyboardInterrupt

    signal.signal(signal.SIGTERM, interrupted)
    try:
        sys.exit(main())
    except KeyboardInterrupt:
        sys.exit(130)
    except (ValueError, OSError, subprocess.SubprocessError) as error:
        print(error, file=sys.stderr)
        sys.exit(2)
