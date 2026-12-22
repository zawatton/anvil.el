"""Token figures exist only for correct answers; no live model is used."""
import importlib.util
import json
import os
from pathlib import Path
import resource
import runpy
import subprocess
import tempfile
import unittest
from unittest.mock import patch

ROOT = Path(__file__).resolve().parents[1]


def load(name, path):
    spec = importlib.util.spec_from_file_location(name, ROOT / path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


grade = load('doc64_grade', 'benchmarks/doc64/grade.py')
cm = load('code_mode_for_grading', 'code-mode/server.py')

# Excerpts of saved live answers.
A_EXPECTED = {'definition': [58448, 58464], 'callers': [[58663, 13]]}
A_MCP = """- Definition: lines **58448\u201358464**, inclusive.
- Every syntactic caller: line **58663**, column **13** (zero-based).
- Textual candidates: lines **58448**, **58663**.
- Dynamic calls: **unknown**."""
A_SHELL = """- Definition: lines **58448\u201358464**, inclusive.
- Syntactic caller: `nelisp-standalone--reader-repl-prelude-source`, at **58663:13** (symbol start; opening `(` at **58663:12**).
- Other textual candidates: **none**. The only other occurrence is the definition name at **58448:7**.
- Dynamic calls: **none known**; runtime-computed calls cannot be ruled out by static inspection."""
A_FAILED = """The required command failed twice with `status: "worker-crash"` and `complete: false`.
Definition span, syntactic callers, textual candidates, and dynamic-call status remain unknown."""

C_COUNTS = [('emacs-lisp-mode', 'looking-at', 24, 1), ('emacs-lisp-mode', 're-search-forward', 136, 16),
            ('emacs-lisp-mode', 'string-match', 4, 2), ('python-mode', 're-search-forward', 304, 18),
            ('python-mode', 'string-match', 22, 2), ('sh-mode', 'looking-at', 25, 2),
            ('sh-mode', 're-search-backward', 24, 1), ('sh-mode', 're-search-forward', 206, 13),
            ('sh-mode', 'string-match', 4, 3)]
# c-mcp-3-answer.txt, unchanged.
C_ANSWER = r'''Total regexp events: **749**  
Globally unique patterns: **57**

Route information is **incomplete**. Missing routes are reported as **unknown**.

| Corpus | API | Route | Events | Unique patterns |
|---|---|---|---:|---:|
| emacs-lisp-mode | looking-at | unknown | 24 | 1 |
| emacs-lisp-mode | re-search-forward | unknown | 136 | 16 |
| emacs-lisp-mode | string-match | unknown | 4 | 2 |
| python-mode | re-search-forward | unknown | 304 | 18 |
| python-mode | string-match | unknown | 22 | 2 |
| sh-mode | looking-at | unknown | 25 | 2 |
| sh-mode | re-search-backward | unknown | 24 | 1 |
| sh-mode | re-search-forward | unknown | 206 | 13 |
| sh-mode | string-match | unknown | 4 | 3 |'''
# c-shell-skill-3-answer.txt, unchanged.
C_FAILED = r'''The required command failed twice with `status: "worker-crash"` and `complete: false` under `ulimit -v 8388608`.

Total regexp events, globally unique patterns, grouped counts, and route completeness could not be determined. Missing routes remain unknown.'''


def events():
    """A trace with the group counts of the live input; one pattern is shared."""
    result, first = [], 0
    for index, (corpus, api, total, unique) in enumerate(C_COUNTS):
        start = first - (index == len(C_COUNTS) - 1)
        result += [[corpus, api, f'p{start + min(i, unique - 1)}'] for i in range(total)]
        first = start + unique
    return result


SUITES = ['full-test.log', 'full-test-A.log', 'full-test-B.log']
RUNS = ['bytecode-p1-integration-0924m-run.log', 'bytecode-p1-integration-0924j-run.log']
ROWS = [('global-set-key', 1), ('global-key-binding', 5), ('start-process-shell-command', 1),
        ('generate-new-buffer', 3), ('forward-symbol', 1)]
B_LOG = ''.join(
    f'=== {s} ===\n   FAILED  2997/6105  nelisp-intern-obarray/format-errors-match-host (0.7 sec)\n'
    'gate report: /x/ert-full.json (ran 5944, failed 1, skipped 161)\n' for s in SUITES
) + ''.join(
    f'=== {s} ===\nagreed=226\nstandalone-failures=77\nparity-failures=3\ndisagreements=11\n'
    + ''.join(f'("/x/subr.el.gz" {name} ("") "a" "b")\n' * count for name, count in ROWS) for s in RUNS)
# b-mcp-1-answer.txt, unchanged.
B_ANSWER = r'''| Suite | PASS | FAIL | Skipped | Terminal verdict | All failing row names |
|---|---:|---:|---:|---|---|
| full-test.log | 5943 | 1 | 161 | FAIL | `nelisp-intern-obarray/format-errors-match-host` |
| full-test-A.log | 5943 | 1 | 161 | FAIL | `nelisp-intern-obarray/format-errors-match-host` |
| full-test-B.log | 5943 | 1 | 161 | FAIL | `nelisp-intern-obarray/format-errors-match-host` |
| bytecode-p1-integration-0924m-run.log | Unknown | Unknown | Unknown | Unknown—no terminal report | Unknown |
| bytecode-p1-integration-0924j-run.log | Unknown | Unknown | Unknown | Unknown—no terminal report | Unknown |

Comparison counts are separate from gate counts:

| Suite | Agreed | Parity-failures | Standalone-failures | Disagreement rows | Distinct disagreement names (5 each) |
|---|---:|---:|---:|---:|---|
| bytecode-p1-integration-0924m-run.log | 226 | 3 | 77 | 11 | `global-set-key`, `global-key-binding`, `start-process-shell-command`, `generate-new-buffer`, `forward-symbol` |
| bytecode-p1-integration-0924j-run.log | 226 | 3 | 77 | 11 | `global-set-key`, `global-key-binding`, `start-process-shell-command`, `generate-new-buffer`, `forward-symbol` |'''
# b-mcp-2-answer.txt, unchanged.
B_TIMEOUT = r'''Unable to report exact results: `anvil-code-run` with `skill=gate-summary`, `handle=logs` timed out twice after 300 seconds per call. No suite data was returned; counts, verdicts, and failing names remain unverified.'''
# b-shell-skill-1-answer.txt, unchanged.
B_CRASH = r'''The required command returned `status: "worker-crash"` with empty output. No complete JSON was produced, so suite counts, verdicts, and failing row names cannot be determined.

All commands inherited `ulimit -v 8388608`; the input was not read by other means.'''


def row(arm, verdict, tokens, repeat=1, task='c'):
    return dict(task=task, arm=arm, repeat=repeat, exit=0, verdict=verdict, tokens=tokens)


class GradeTest(unittest.TestCase):
    def setUp(self):
        Path('.lane-tmp').mkdir(exist_ok=True)
        directory = tempfile.TemporaryDirectory(dir='.lane-tmp')
        self.addCleanup(directory.cleanup)
        self.root = Path(directory.name).resolve()
        (self.root / 'events.json').write_text(json.dumps(events()))
        (self.root / 'gates.log').write_text(B_LOG)
        (self.root / 'expected.json').write_text(json.dumps(A_EXPECTED))
        self.c = grade.expected_for('c', self.root / 'events.json')
        self.b = grade.expected_for('b', self.root / 'gates.log')
        self.a = grade.expected_for('a', None, self.root / 'expected.json')

    def verdict(self, task, answer):
        return grade.grade(task, answer, getattr(self, task))[0]

    def test_saved_answers(self):
        self.assertEqual((self.c['events'], self.c['unique_patterns']), (749, 57))
        for task, answer in [('a', A_MCP), ('a', A_SHELL), ('b', B_ANSWER), ('c', C_ANSWER)]:
            self.assertEqual(grade.grade(task, answer, getattr(self, task)),
                             ('correct', 'matches expected data'))
        for task, answer in [('a', A_FAILED), ('c', C_FAILED),
                             ('b', B_TIMEOUT), ('b', B_CRASH)]:
            self.assertEqual(self.verdict(task, answer), 'incorrect')

    def test_stated_unknowns_are_not_failures(self):
        for task, answer in [('a', A_MCP), ('b', B_ANSWER), ('c', C_ANSWER)]:
            for sentence in ['Dynamic calls cannot be determined statically and remain undetermined.',
                             'Each full-test run failed one test.',
                             'Routes could not be determined; they are unverified.']:
                self.assertEqual(self.verdict(task, answer + '\n' + sentence), 'correct')

    def test_formatting_is_tolerated(self):
        subtotal = '| Corpus | Events | Unique patterns |\n|---|---:|---:|\n| sh-mode | 259 | 18 |\n\n'
        for task, answer in [('a', A_MCP.replace('\u2013', '-')),
                             ('b', B_ANSWER.replace('5943', '5,943').replace('\u2014', '-')),
                             ('c', subtotal + C_ANSWER)]:
            self.assertEqual(self.verdict(task, answer), 'correct')

    def test_admitted_failure_overrides_right_numbers(self):
        for task, answer in [('a', A_MCP), ('b', B_ANSWER), ('c', C_ANSWER)]:
            self.assertEqual(self.verdict(task, answer + '\nThe first run ended in worker-crash.'),
                             'incorrect')

    def test_one_altered_value_is_incorrect(self):
        for task, answer, changes in [
                ('c', C_ANSWER, [('| 304 | 18 |', '| 305 | 18 |'), ('| 304 | 18 |', '| 304 | 17 |'),
                                 ('events: **749**', 'events: **748**'),
                                 ('patterns: **57**', 'patterns: **58**'),
                                 ('| sh-mode | string-match | unknown | 4 | 3 |', '')]),
                ('a', A_SHELL, [('58464', '58465'), ('**58663:13**', '**58663:12**'),
                                ('**58663:13**', '**58663:13** and 60000:2'),
                                ('**58663:13**', '**58663:13** and line 60000')]),
                ('b', B_ANSWER, [('5943', '5944'), ('| 161 |', '| 160 |'), ('| 226 |', '| 225 |'),
                                 ('| 11 |', '| 12 |'), ('`forward-symbol`', '`backward-symbol`'),
                                 ('format-errors-match-host', 'format-errors'),
                                 ('| Unknown | Unknown | Unknown |', '| 0 | 0 | 0 |')])]:
            for old, new in changes:
                with self.subTest(task=task, new=new):
                    self.assertIn(old, answer)
                    self.assertEqual(self.verdict(task, answer.replace(old, new, 1)), 'incorrect')

    def test_unknown_task_or_missing_expected_is_ungraded(self):
        self.assertEqual(grade.grade('z', C_ANSWER, self.c)[0], 'ungraded')
        for expected in (None, grade.expected_for('a', None, None),
                         grade.expected_for('c', self.root / 'absent')):
            self.assertEqual(grade.grade('c', C_ANSWER, expected)[0], 'ungraded')

    def test_failed_arm_has_no_median_or_reduction(self):
        summary = grade.summarize([row('shell', 'correct', 20000), row('shell-skill', 'incorrect', 6000)])
        failed = summary['c', 'shell-skill']
        self.assertEqual((failed['tokens'], failed['reduction'], failed['status']),
                         (None, None, 'INVALID 0/1 correct'))
        summary = grade.summarize([row('shell', 'incorrect', 20000), row('mcp', 'correct', 6000)])
        self.assertIsNone(summary['c', 'mcp']['reduction'])
        summary = grade.summarize([row('shell', 'correct', 20000), row('mcp', 'correct', 5000)])
        self.assertEqual(summary['c', 'mcp']['reduction'], .75)

    def test_one_bad_run_invalidates_the_arm(self):
        for bad in [row('mcp', 'incorrect', 1), row('mcp', 'ungraded', 1), row('mcp', 'correct', 0),
                    dict(task='c', arm='mcp', tokens=1),
                    dict(row('mcp', 'correct', 9), exit=1)]:
            summary = grade.summarize([row('mcp', 'correct', 9), row('mcp', 'correct', 9), bad])
            self.assertEqual((summary['c', 'mcp']['tokens'], summary['c', 'mcp']['status']),
                             (None, 'INVALID 2/3 correct'))

    def test_command_line_exit_status(self):
        path = self.root / 'live-results.json'
        for verdict, code in (('correct', 0), ('incorrect', 1)):
            path.write_text(json.dumps([row('mcp', verdict, 5)]))
            with patch('builtins.print'):
                self.assertEqual(grade.main(['summarize', str(path)]), code)


class LiveRunnerTest(unittest.TestCase):
    def setUp(self):
        Path('.lane-tmp').mkdir(exist_ok=True)
        directory = tempfile.TemporaryDirectory(dir='.lane-tmp')
        self.addCleanup(directory.cleanup)
        self.root = Path(directory.name).resolve()
        (self.root / 'events.json').write_text(json.dumps(events()))

    def live(self, arm, model, codex_body):
        """Run the real script for one arm, or for all arms when ARM is None."""
        codex = self.root / 'codex'
        codex.write_text('#!/bin/sh\n' + codex_body)
        codex.chmod(0o700)
        argv = ['live_minimal.py', '--out', str(self.root / 'out'), '--input-dir', str(self.root),
                '--codex', str(codex), '--cpu', os.environ.get('ANVIL_LANE_CPUS', '10').split(',')[0], '--task', 'c', '--repeats', '1'] + (['--arm', arm] if arm else [])
        with patch('sys.argv', argv), patch('sys.path', list(os.sys.path)), \
             patch('subprocess.run', side_effect=model), \
             patch('resource.getrlimit', return_value=(resource.RLIM_INFINITY,) * 2), \
             patch('resource.setrlimit'), patch.dict('os.environ'), \
             patch('os.sched_setaffinity'), patch('builtins.print'):
            try:
                runpy.run_path(str(ROOT / 'benchmarks/doc64/live_minimal.py'))
                code = 0
            except SystemExit as error:
                code = error.code
        return code, json.loads((self.root / 'out/live-results.json').read_text())

    def test_failed_preflight_spends_no_tokens(self):
        calls = []
        code, rows = self.live('shell-skill', lambda *a, **k: calls.append(a),
                               'echo \'{"status":"worker-crash"}\'\nexit 1\n')
        self.assertEqual(calls, [])
        self.assertTrue(code)
        self.assertEqual((rows[0]['blocked'], rows[0]['verdict'], rows[0]['tokens']),
                         (True, 'ungraded', None))
        self.assertIn('worker-crash', rows[0]['reason'])

    @staticmethod
    def answer(command, **kwargs):
        for event in [dict(type='item.completed', item=dict(type='agent_message', text=C_ANSWER)),
                      dict(type='turn.completed', usage=dict(input_tokens=10, output_tokens=1))]:
            kwargs['stdout'].write(json.dumps(event) + '\n')
        return type('Done', (), {'returncode': 0})

    def test_passing_preflight_runs_the_model(self):
        prompts = []
        def model(command, **kwargs):
            prompts.append(command[-1])
            return self.answer(command, **kwargs)
        code, rows = self.live('shell-skill', model, 'echo \'{"complete":true}\'\n')
        self.assertEqual((code, len(prompts), rows[0]['verdict']), (0, 1, 'correct'))

    def test_blocked_arm_does_not_stop_the_others(self):
        real = subprocess.Popen

        class Mcp:
            returncode = 0
            def communicate(self, text=None, timeout=None):
                value = json.dumps(dict(status='ok', complete=True))
                return json.dumps(dict(id=2, result=dict(content=[dict(text=value)]))) + '\n', None

        def popen(command, **kwargs):
            return Mcp() if command[0] == 'bash' else real(command, **kwargs)

        with patch('subprocess.Popen', side_effect=popen):
            code, rows = self.live(None, self.answer, 'exit 1\n')
        self.assertTrue(code)
        self.assertEqual({(r['arm'], r['verdict']) for r in rows},
                         {('shell', 'correct'), ('mcp', 'correct'), ('shell-skill', 'ungraded')})

    def test_interrupted_run_still_has_a_verdict(self):
        def model(*args, **kwargs):
            raise KeyboardInterrupt
        with self.assertRaises(KeyboardInterrupt):
            self.live('shell', model, 'exit 0\n')
        rows = json.loads((self.root / 'out/live-results.json').read_text())
        self.assertEqual((rows[0]['verdict'], rows[0]['reason']), ('incorrect', 'run did not finish'))

    def test_run_is_graded_at_once(self):
        code, rows = self.live('shell', self.answer, 'exit 0\n')
        self.assertEqual((code, rows[0]['verdict'], rows[0]['tokens']), (0, 'correct', 11))
        self.assertEqual(len(rows[0]['answer_sha256']), 64)


class BwrapFailureTest(unittest.TestCase):
    def run_with_fake(self, message):
        Path('.lane-tmp').mkdir(exist_ok=True)
        with tempfile.TemporaryDirectory(dir='.lane-tmp') as directory:
            root = Path(directory).resolve()
            fake = root / 'bwrap'
            fake.write_text(f'#!/bin/sh\n: > "{root}/ran"\necho "{message}" >&2\nexit 1\n')
            fake.chmod(0o700)
            server = cm.Server({'state_root': str(root / 'state'), 'inputs': {}})
            path = f'{root}:{os.environ["PATH"]}'
            # The worker gets an empty environment, so lookup uses os.defpath.
            with patch.dict('os.environ', PATH=path), patch.object(os, 'defpath', path):
                result = server.run('1')
            self.assertTrue((root / 'ran').exists(), 'fake bwrap was not used')
            return result

    def test_bwrap_setup_failure_is_confinement_unavailable(self):
        result = self.run_with_fake('bwrap: setting up uid map: secret-detail')
        self.assertEqual(result['status'], 'confinement-unavailable')
        self.assertNotIn('secret-detail', cm.encode(result))

    def test_other_failure_is_worker_crash(self):
        self.assertEqual(self.run_with_fake('emacs: bwrap: later text')['status'], 'worker-crash')


class TotalInputTest(unittest.TestCase):
    """The published metric is total input, and obeys the same validity rule."""

    def row(self, arm, total, verdict='correct'):
        return dict(task='c', arm=arm, exit=0, verdict=verdict, tokens=10, usage={'input_tokens': total})

    def test_reduction_uses_total_input(self):
        item = grade.summarize([self.row('shell', 1000), self.row('mcp', 600)])['c', 'mcp']
        self.assertEqual(item['input'], 600)
        self.assertAlmostEqual(item['input_reduction'], 0.4)

    def test_failed_run_hides_total_input(self):
        item = grade.summarize([self.row('shell', 1000), self.row('mcp', 600),
                                self.row('mcp', 10, 'incorrect')])['c', 'mcp']
        self.assertIsNone(item['input'])
        self.assertIsNone(item['input_reduction'])


if __name__ == '__main__':
    unittest.main()
