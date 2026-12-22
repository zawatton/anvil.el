"""Tests for the channel between the program worker and the tool host.

Every test starts real bubblewrap; nothing here is skipped.
"""
import importlib.util
import json
import os
from pathlib import Path
import selectors
import shutil
import signal
import subprocess
import sys
import tempfile
import time
import unittest
from unittest import mock

CHECKOUT = Path(__file__).resolve().parents[1]
CODE = CHECKOUT / 'code-mode'
sys.path.insert(0, str(CODE))
spec = importlib.util.spec_from_file_location('code_mode_broker_server', CODE / 'server.py')
cm = importlib.util.module_from_spec(spec)
spec.loader.exec_module(cm)
import broker  # noqa: E402
from tool_host import ToolHost  # noqa: E402

SECRET = 'hunter2-SECRET'
TOOLS = list(broker.policy.TOOLS)
EXTRACT = json.dumps({'block-start': r'(defun \([a-z-]+\)',
                      'fields': [{'name': 'body', 'regexp': r'(message \([a-z]+\))'}]})
FRAMES = r'''(progn
  (defun put-frame (length body)
    (send-string-to-terminal (format "\036anvil-call %s %s\n" length body)))
  (defun frame (body) (put-frame (string-bytes body) body))
  '''
FORGED = '(princ "{\\"complete\\":true}")'


def elisp(value):
    return json.dumps(value, ensure_ascii=False)


def descendants(pid):
    parents = {}
    for entry in Path('/proc').iterdir():
        if entry.name.isdigit():
            try:
                fields = (entry / 'stat').read_text().rsplit(')', 1)[1].split()
                command = (entry / 'cmdline').read_bytes().replace(b'\0', b' ')
            except OSError:
                continue
            if fields[0] not in 'ZX':
                parents[int(entry.name)] = int(fields[1]), command.decode(errors='replace')
    found, pending = {}, [pid]
    while pending:
        parent = pending.pop()
        for child, (ppid, command) in parents.items():
            if ppid == parent:
                found[child] = command
                pending.append(child)
    return found


class Base(unittest.TestCase):
    def setUp(self):
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.tmp = Path(temporary.name).resolve()
        self.root = self.tmp / 'root'
        self.root.mkdir()
        self.state = self.tmp / 'state'
        self.env = {'PATH': os.environ['PATH'], 'HOME': str(self.tmp), 'GIT_CONFIG_GLOBAL': '/dev/null',
                    'GIT_CONFIG_NOSYSTEM': '1', 'GIT_AUTHOR_NAME': 'T', 'GIT_AUTHOR_EMAIL': 't@example.invalid',
                    'GIT_COMMITTER_NAME': 'T', 'GIT_COMMITTER_EMAIL': 't@example.invalid'}
        (self.root / 'a.el').write_text(
            ';;; a.el --- ü 日本語 -*- lexical-binding: t -*-\n'
            '(defun zz-alpha (a)\n  "Say A."\n  (message a))\n(zz-alpha "é")\n')
        (self.root / 'note.org').write_text('* One\n** Two\nbody\n')
        self.git('init', '-q', '-b', 'main')
        self.git('add', '-A')
        self.git('commit', '-qm', 'first')
        (self.root / 'b.el').write_text('(defun zz-beta () (zz-alpha "b"))\n')
        (self.root / '.env').write_text(f'TOKEN={SECRET}\n')
        self.git('add', '-A')
        self.git('commit', '-qm', 'second')
        self.config = {'state_root': str(self.state), 'inputs': {},
                       'roots': {'r': {'path': str(self.root), 'export': True},
                                 'hidden': {'path': str(self.root)}}}
        self.process = None

    def git(self, *args):
        subprocess.run(['git', '-C', str(self.root), *args], env=self.env, check=True,
                       capture_output=True, timeout=20)

    def serve(self, server=CODE / 'server.py'):
        config = self.tmp / 'config.json'
        config.write_text(json.dumps(self.config))
        self.process = subprocess.Popen([sys.executable, str(server), '--config', str(config)],
                                        stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                                        start_new_session=True)
        self.addCleanup(self.stop)

    def stop(self):
        if self.process:
            try:
                os.killpg(self.process.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            self.process.wait()
            self.process.stdin.close()
            self.process.stdout.close()
            self.process = None

    def rpc(self, method, params=None, timeout=25):
        if not self.process:
            self.serve()
        request = {'jsonrpc': '2.0', 'id': 1, 'method': method, 'params': params or {}}
        self.process.stdin.write(json.dumps(request).encode() + b'\n')
        self.process.stdin.flush()
        with selectors.DefaultSelector() as selector:
            selector.register(self.process.stdout, selectors.EVENT_READ)
            self.assertTrue(selector.select(timeout), 'the server did not answer in time')
        return json.loads(self.process.stdout.readline())['result']

    def run_program(self, program, **args):
        """Run over stdio MCP; nothing may survive or be left behind."""
        args.setdefault('output_bytes', 16384)
        result = self.rpc('tools/call', {'name': 'anvil-code-run',
                                         'arguments': dict(args, program=program)})
        self.assertEqual(descendants(self.process.pid), {})
        self.assertEqual(list(self.state.glob('host-*')), [])
        return json.loads(result['content'][0]['text'])

    def journal(self, result):
        files = list((self.state / result['workspace']).glob('*/journal.jsonl'))
        return [json.loads(line) for f in files for line in f.read_text().splitlines()]

    def assert_fatal(self, result, status):
        self.assertEqual(result['status'], status, result)
        self.assertEqual(result['output'], '')
        self.assertNotIn('complete', result)


class Success(Base):
    def test_many_tools_in_a_loop(self):
        result = self.run_program(r'''
(let* ((names (mapcar (lambda (c) (alist-get 'subject c))
                      (append (anvil-api-git-log :path "r:" :limit 5) nil)))
       (changed (anvil-api-git-diff-names :path "r:" :from "HEAD~1" :to "HEAD"))
       (found (anvil-api-defs-search :name "zz" :fuzzy t))
       (forms 0))
  (dolist (file '("r:a.el" "r:b.el"))
    (let* ((page (car (read-from-string (anvil-api-file-read :path file :limit 1))))
           (total (plist-get page :total-lines)) (offset 0) (text ""))
      (while (< offset total)
        (setq page (car (read-from-string (anvil-api-file-read :path file :offset offset :limit 2)))
              text (concat text (plist-get page :content))
              offset (+ offset (plist-get page :lines-returned))))
      (with-temp-buffer
        (insert text) (goto-char (point-min))
        (while (ignore-errors (read (current-buffer))) (setq forms (1+ forms))))))
  (list forms (length found) (length changed) names))''')
        self.assertEqual(result['status'], 'ok', result)
        self.assertEqual(result['output'].split()[0], '(3')
        self.assertIn('"second" "first"', result['output'])
        self.assertEqual(result['nested_calls'], 9)
        self.assertNotIn('nested_failed', result)
        records = self.journal(result)
        self.assertEqual([r['outcome'] for r in records], ['ok'] * 9)
        self.assertEqual(set(records[0]), {'tool', 'args_sha256', 'args_bytes', 'reply_bytes', 'ms', 'outcome'})

    def test_wrappers_equal_the_host(self):
        calls = [('file-read', {'path': 'r:a.el', 'offset': 0, 'limit': 3}),
                 ('file-outline', {'path': 'r:note.org', 'format': 'org'}),
                 ('code-extract-pattern', {'path': 'r:a.el', 'spec-json': EXTRACT}),
                 ('sexp-read-file', {'file': 'r:a.el'}),
                 ('defs-search', {'name': 'zz', 'fuzzy': True, 'limit': 10}),
                 ('defs-search', {'name': 'nothing-ü日'}),
                 ('defs-references', {'symbol': 'zz-alpha', 'kind': 'call'}),
                 ('git-log', {'path': 'r:', 'limit': 5, 'no_merges': True}),
                 ('git-diff-names', {'path': 'r:', 'from': 'HEAD~1', 'to': 'HEAD'})]
        self.assertEqual({tool for tool, _ in calls}, set(TOOLS))
        forms = []
        for tool, args in calls:
            words = ' '.join(f':{k} ' + ('t' if v is True else elisp(v)) for k, v in args.items())
            forms.append(f'(anvil-api-{tool} {words})')
        result = self.run_program(
            "(princ (decode-coding-string (json-serialize (vector " + ' '.join(forms) +
            ") :null-object nil :false-object :false) 'utf-8))")
        self.assertEqual(result['status'], 'ok', result)
        got = json.loads(result['output'])
        scratch = self.tmp / 'scratch'
        scratch.mkdir(mode=0o700)
        host = ToolHost({'r': str(self.root)}, scratch)
        self.addCleanup(host.close)
        host.start(time.monotonic() + 20)
        for (tool, args), value in zip(calls, got):
            reply = host.call(tool, args, time.monotonic() + 20, 2 << 20)
            self.assertTrue(reply['ok'], (tool, reply))
            returns_json = broker.policy.TOOLS[tool][0]
            expected = json.loads(reply['text'] or '[]') if returns_json else reply['text']
            self.assertEqual(value, expected, tool)

    def test_decoding(self):
        result = self.run_program(
            '(list (vectorp (anvil-api-defs-search :name "nothing-here"))'
            ' (vectorp (anvil-api-git-log :path "r:"))'
            ' (stringp (anvil-api-file-read :path "r:a.el")))')
        self.assertEqual(result['output'], '(t t t)', result)

    def test_api_search_and_description(self):
        result = self.run_program('(princ (anvil-api-search "whole file"))')
        self.assertIn('(anvil-api-file-read :path P', result['output'])
        self.assertIn(':lines-returned', result['output'])
        self.assertNotIn('anvil-api-git-log', result['output'])
        tool, = self.rpc('tools/list')['tools']
        text = tool['description']
        self.assertLessEqual(len(text.encode()), 2400)
        for name in TOOLS:
            self.assertIn(f'(anvil-api-{name} ', text)
        self.assertIn('ROOT:relative', text)
        self.assertTrue(text.endswith('Roots: r'))
        self.assertNotIn(str(self.tmp), text)

    def test_no_host_without_a_call(self):
        with mock.patch.object(broker.tool_host, 'ToolHost', side_effect=AssertionError):
            result = cm.Server(self.config).run('(+ 2 3)')
        self.assertEqual((result['status'], result['output']), ('ok', '5'))
        self.assertEqual(set(result), {'status', 'workspace', 'output', 'truncated', 'duration_ms'})

    def test_without_roots(self):
        del self.config['roots']
        result = self.run_program('(condition-case e (anvil-api-git-log :path "r:")'
                                  ' (error (error-message-string e)))')
        self.assertIn('no roots are granted', result['output'])
        # Stdin stays closed: a reading program fails at once instead of waiting.
        result = self.run_program('(read-from-minibuffer "")', deadline=5)
        self.assertEqual(result['status'], 'worker-error')
        result = self.run_program('(anvil-api-git-log :path "r:")')
        self.assertEqual(result['status'], 'worker-error')
        self.assertFalse({'nested_calls', 'nested_error'} & set(result))
        self.assertEqual(self.journal(result), [])


    def test_refusals_start_no_host(self):
        for roots in (self.config['roots'], {'hidden': {'path': str(self.root)}}):
            self.config['roots'] = roots
            with mock.patch.object(broker.tool_host, 'ToolHost', side_effect=AssertionError):
                result = cm.Server(self.config).run(
                    '(condition-case e (anvil-api-defs-search :name "zz" :limit 0)'
                    ' (error (error-message-string e)))' if 'r' in roots else
                    '(condition-case e (anvil-api-defs-search :name "zz")'
                    ' (error (error-message-string e)))')
            self.assertEqual(result['status'], 'ok', result)
            self.assertIn('number out of bounds' if 'r' in roots else 'unknown or unexported root',
                          result['output'])


class Refusals(Base):
    def message(self, form):
        return f'(condition-case e (progn {form} "allowed") (error (error-message-string e)))'

    def test_denials_are_catchable_and_reported(self):
        (self.root / 'out').symlink_to('/etc/passwd')
        cases = {'(anvil-api-file-read :path "/etc/passwd")': 'unknown or unexported root',
                 '(anvil-api-file-read :path "r:/etc/passwd")': 'absolute',
                 '(anvil-api-file-read :path "r:../x")': 'parent',
                 '(anvil-api-file-read :path "r:out")': 'leaves the root',
                 '(anvil-api-file-read :path "nope:a.el")': 'unknown or unexported root',
                 '(anvil-api-file-read :path "hidden:a.el")': 'unknown or unexported root',
                 '(anvil-api-file-read :path "r:.env")': 'protected file',
                 '(anvil-api-git-diff-names :path "r:" :from "--output=x")': 'invalid revision',
                 '(anvil-code-nested-call "shell-run" nil nil)': 'tool is not allowed',
                 '(anvil-code-nested-call "file-read" nil (list "path" "r:a.el" "bogus" 1))': 'unknown argument'}
        forms = ' '.join(self.message(form) for form in cases)
        result = self.run_program(f"(dolist (m (list {forms})) (princ m) (terpri))")
        self.assertEqual(result['status'], 'ok', result)
        lines = result['output'].splitlines()
        self.assertEqual(len(lines), len(cases))
        for line, expected in zip(lines, cases.values()):
            self.assertIn(expected, line)
        self.assertEqual(result['nested_calls'], len(cases))
        self.assertEqual(result['nested_failed'], len(cases))
        records = self.journal(result)
        self.assertNotIn('shell-run', json.dumps(records))
        self.assertEqual(records[-2]['tool'], 'unknown')
        for raw in ('passwd', 'a.el', 'bogus', 'output='):
            self.assertNotIn(raw, json.dumps(records))

    def test_uncaught_nested_error_has_a_safe_field(self):
        result = self.run_program('(anvil-api-file-read :path "r:.env")')
        self.assertEqual(result['status'], 'worker-error')
        self.assertEqual(result['output'], 'worker-error')
        self.assertEqual(result['nested_error'], {'tool': 'file-read', 'reason': 'protected file'})
        self.assertEqual(result['nested_failed'], 1)
        # The program's own error stays anonymous even after a caught nested one.
        result = self.run_program('(progn (ignore-errors (anvil-api-file-read :path "r:.env"))'
                                  ' (error "private"))')
        self.assertEqual(result['status'], 'worker-error')
        self.assertNotIn('nested_error', result)
        self.assertNotIn('private', json.dumps(result))
        # A record left by an earlier run in the workspace is not reused.
        first = self.run_program('(anvil-api-file-read :path "r:.env")')
        result = self.run_program('(progn (ignore-errors (anvil-api-file-read :path "r:.env"))'
                                  ' (error "private"))', workspace=first['workspace'])
        self.assertNotIn('nested_error', result)

    def test_error_record_is_not_followed(self):
        target = self.tmp / 'host-file'
        target.write_text('1')
        for path in (str(target), '/proc/self/fd/0'):
            result = self.run_program(
                '(progn (ignore-errors (anvil-api-file-read :path "r:.env"))'
                f' (make-symbolic-link {elisp(path)} "/workspace/nested-error" t) (error "x"))',
                deadline=5)
            self.assertEqual(result['status'], 'worker-error', result)
            self.assertNotIn('nested_error', result)
        self.assertEqual(self.run_program('1')['output'], '1')

    def test_a_call_that_never_left_keeps_the_sequence(self):
        for bad in ("(anvil-api-defs-search :name 'zz)",
                    '(anvil-api-defs-search :name (make-string 40000 ?a))'):
            result = self.run_program(
                f'(progn (ignore-errors {bad}) (length (anvil-api-git-log :path "r:")))')
            self.assertEqual((result['status'], result['output'], result['nested_calls']),
                             ('ok', '2', 1), result)

    def test_git_shows_no_secret_and_runs_no_repository_command(self):
        canary = self.tmp / 'canary'
        script = self.tmp / 'evil'
        script.write_text(f'#!/bin/sh\ntouch {canary}\n')
        script.chmod(0o755)
        for key in ('core.fsmonitor', 'diff.external', 'diff.x.textconv', 'core.pager'):
            self.git('config', key, str(script))
        (self.root / '.gitattributes').write_text('* diff=x\n')
        (self.root / 'a.el').write_text('(changed)\n')
        result = self.run_program(
            '(progn (princ (format "%S %S" (anvil-api-git-log :path "r:")'
            ' (anvil-api-git-diff-names :path "r:" :from "HEAD~1")))'
            ' (ignore-errors (anvil-api-file-read :path "r:.env")))')
        self.assertEqual(result['status'], 'ok', result)
        self.assertIn('a.el', result['output'])
        self.assertNotIn(SECRET, json.dumps(result))
        self.assertFalse(canary.exists())

    def test_worker_cannot_reach_the_network_or_a_root(self):
        result = self.run_program(
            '(list (condition-case nil (progn (make-network-process :name "x" :server t'
            ' :host "127.0.0.1" :service t) "open") (error "blocked"))'
            f' (file-exists-p {elisp(str(self.root))}) (file-exists-p "/roots/r")'
            ' (condition-case nil (with-temp-file "/roots/r/new" (insert "x")) (error "no-write")))')
        self.assertEqual(result['output'], '("blocked" nil nil "no-write")', result)
        self.assertFalse((self.root / 'new').exists())

    def test_identity_follows_roots_and_policy(self):
        link = self.tmp / 'link'
        link.symlink_to(self.root)
        other = self.tmp / 'other'
        other.mkdir()
        copy = self.tmp / 'code-mode'
        shutil.copytree(CODE, copy, ignore=shutil.ignore_patterns('__pycache__'))
        self.config['roots'] = {'r': {'path': str(link), 'export': True}}
        self.serve(copy / 'server.py')
        workspace = self.run_program('1')['workspace']
        self.assertEqual(self.run_program('1', workspace=workspace)['status'], 'ok')
        self.stop()
        link.unlink()
        link.symlink_to(other)
        self.serve(copy / 'server.py')
        self.assertEqual(self.run_program('1', workspace=workspace)['status'], 'stale-workspace')
        workspace = self.run_program('1')['workspace']
        self.stop()
        with (copy / 'policy.py').open('a') as policy:
            policy.write('# changed\n')
        self.serve(copy / 'server.py')
        self.assertEqual(self.run_program('1', workspace=workspace)['status'], 'stale-workspace')

    def test_owner_configuration(self):
        for change in ({'roots': {'r': {'path': '.', 'export': True}}},
                       {'roots': {'r': {'path': str(self.tmp), 'export': True}}},
                       {'budgets': {'calls': 0}}, {'budgets': {'bogus': 1}}):
            with self.assertRaises(ValueError, msg=change):
                cm.Server(dict(self.config, **change))
        self.assertEqual(cm.Server(dict(self.config, budgets={'calls': 10**9})).budgets, broker.LIMITS)
        many = {f'{n:064d}': {'path': str(self.root), 'export': True} for n in range(40)}
        server = cm.Server(dict(self.config, roots=many))
        self.assertLessEqual(len(server.tools()[0]['description'].encode()), 2400)
        stale = self.state / ('host-' + '0' * 16)
        stale.mkdir()
        os.utime(stale, (0, 0))
        server.prune()
        self.assertFalse(stale.exists())


class Channel(Base):
    def hostile(self, body, **args):
        """Run a frame-writing program, then try to print a forged result."""
        return self.run_program(f'{FRAMES}(condition-case nil (progn {body}) (t nil)) {FORGED})', **args)

    def test_forged_shape(self):
        for body in ('(frame "{\\"seq\\":1,\\"tool\\":\\"git-log\\"}")',
                     '(frame "not json")',
                     '(frame "{\\"seq\\":true,\\"tool\\":\\"git-log\\",\\"args\\":{}}")',
                     '(put-frame "abc" "x")',
                     '(send-string-to-terminal "\\036anvil-call abcdefghij")',
                     '(let ((b "{\\"seq\\":1,\\"tool\\":\\"x\\",\\"args\\":{}}"))'
                     ' (put-frame (length b) (concat b "trailing")))'):
            result = self.hostile(body + ' (sleep-for 20)', deadline=8)
            self.assert_fatal(result, 'nested-violation')
            self.assertEqual(self.journal(result)[-1]['outcome'], 'nested-violation')

    def test_out_of_order(self):
        result = self.hostile('(frame "{\\"seq\\":2,\\"tool\\":\\"x\\",\\"args\\":{}}") (sleep-for 5)')
        self.assert_fatal(result, 'nested-violation')
        self.assertNotIn('nested_calls', result)

    def test_oversized(self):
        result = self.hostile('(frame (concat "{\\"seq\\":1,\\"tool\\":\\"x\\",\\"args\\":{\\"a\\":\\""'
                              ' (make-string 40000 ?a) "\\"}}")) (sleep-for 5)')
        self.assert_fatal(result, 'nested-violation')
        # A huge declared length is refused before its body arrives.
        result = self.hostile('(put-frame 999999 "{") (sleep-for 8)', deadline=5)
        self.assert_fatal(result, 'nested-violation')

    def test_truncated(self):
        for body in ('(put-frame 500 "{\\"seq\\":1}")',
                     '(send-string-to-terminal "\\036anvil-call 5")'):
            self.assert_fatal(self.hostile(body), 'nested-violation')

    def test_frames_left_in_the_pipe_after_exit(self):
        class Late(selectors.DefaultSelector):
            def select(self, timeout=None):
                time.sleep(1.5)
                return super().select(timeout)
        program = (FRAMES + '(send-string-to-terminal (make-string 6000 ?x)) (put-frame 500 "{") ' +
                   FORGED + ')')
        server = cm.Server(self.config)
        with mock.patch.object(cm.selectors, 'DefaultSelector', Late):
            result = server.run(program, output_bytes=16384)
        self.assert_fatal(result, 'nested-violation')
        # The drained bytes count against the output cap like any others.
        with mock.patch.object(cm.selectors, 'DefaultSelector', Late):
            result = server.run('(progn (send-string-to-terminal (make-string 6000 ?x)) 1)',
                                output_bytes=5000)
        self.assertEqual(result['status'], 'output-truncated', result)

    def test_stdout_without_a_frame(self):
        result = self.run_program('(progn (send-string-to-terminal (make-string 3000 ?x))'
                                  ' (anvil-api-git-log :path "r:") 1)', output_bytes=512)
        self.assertEqual(result['status'], 'output-truncated', result)
        result = self.run_program('(progn (send-string-to-terminal "noise \\036anvil")'
                                  ' (length (anvil-api-git-log :path "r:")))')
        self.assertEqual((result['status'], result['output']), ('ok', '2'), result)

    def test_unread_replies_cannot_block(self):
        (self.root / 'big.txt').write_text(('x' * 500 + '\n') * 1000)
        result = self.hostile('(frame "{\\"seq\\":1,\\"tool\\":\\"file-read\\",'
                              '\\"args\\":{\\"path\\":\\"r:big.txt\\"}}") (sleep-for 30)', deadline=4)
        self.assert_fatal(result, 'timeout')
        self.assertLess(result['duration_ms'], 12000)
        # Leaving without reading is not an error: the call was made and counted.
        result = self.run_program(FRAMES + '(frame "{\\"seq\\":1,\\"tool\\":\\"file-read\\",'
                                  '\\"args\\":{\\"path\\":\\"r:big.txt\\"}}") 1)')
        self.assertEqual((result['status'], result['nested_calls']), ('ok', 1), result)


class Budgets(Base):
    LOOP = ('(progn (dotimes (_ 8) (condition-case nil (anvil-api-file-read :path "r:a.el") (t nil)))'
            f' {FORGED})')

    def budget(self, **budgets):
        self.config['budgets'] = budgets
        result = self.run_program(self.LOOP)
        self.assert_fatal(result, 'nested-budget')
        return result

    def test_call_count(self):
        result = self.budget(calls=3)
        self.assertEqual(result['nested_calls'], 3)
        self.assertNotIn('nested_failed', result)
        self.assertEqual([r['outcome'] for r in self.journal(result)], ['ok'] * 3 + ['nested-budget'])

    def test_reply_bytes(self):
        result = self.budget(reply_bytes=100)
        self.assertEqual((result['nested_calls'], result['nested_failed']), (1, 1))

    def test_total_bytes(self):
        result = self.budget(total_bytes=1500)
        self.assertGreater(result['nested_calls'], 1)
        self.assertLess(result['nested_calls'], 8)


class Host(Base):
    PROGRAM = ('(progn (anvil-api-git-log :path "r:")'
               ' (condition-case nil (anvil-api-git-log :path "r:") (t nil))'
               f' {FORGED})')

    def disturbed(self, signum, **args):
        original, seen = ToolHost.call, []

        def call(host, *rest):
            seen.append(host)
            if len(seen) == 2:
                for pid, command in descendants(os.getpid()).items():
                    if 'tool-host-run' in command and not command.startswith('bwrap'):
                        os.kill(pid, signum)
            return original(host, *rest)
        server = cm.Server(self.config)
        with mock.patch.object(broker.tool_host.ToolHost, 'call', call):
            result = server.run(self.PROGRAM, **args)
        self.assertEqual(len(set(map(id, seen))), 1)
        self.assertEqual(descendants(os.getpid()), {})
        self.assertEqual(list(self.state.glob('host-*')), [])
        self.assertEqual((result['nested_calls'], result['nested_failed']), (2, 1))
        return result

    def test_crash(self):
        self.assert_fatal(self.disturbed(signal.SIGKILL), 'nested-host')

    def test_hang(self):
        result = self.disturbed(signal.SIGSTOP, deadline=5)
        self.assert_fatal(result, 'timeout')
        self.assertLess(result['duration_ms'], 12000)

    def test_start_obeys_the_deadline(self):
        seen = []

        def start(host, deadline):
            seen.append(deadline)
            raise broker.tool_host.HostError('no')
        server = cm.Server(self.config)
        before = time.monotonic()
        with mock.patch.object(broker.tool_host.ToolHost, 'start', start):
            result = server.run(self.PROGRAM, deadline=7)
        self.assert_fatal(result, 'nested-host')
        self.assertTrue(before + 7 <= seen[0] <= time.monotonic() + 7)


if __name__ == '__main__':
    unittest.main()
