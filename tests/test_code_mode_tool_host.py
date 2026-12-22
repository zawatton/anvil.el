"""Confinement and equality tests for code-mode/tool_host.py.

Every test starts real bubblewrap; nothing here is skipped.
"""
import json
import os
from pathlib import Path
import signal
import subprocess
import sys
import tempfile
import time
from types import SimpleNamespace
import unittest
from unittest import mock

CHECKOUT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(CHECKOUT / 'code-mode'))
import tool_host  # noqa: E402
from tool_host import HostError, ToolHost, policy  # noqa: E402

SECRET = 'hunter2-SECRET'
BIG = 2 << 20
SPEC = json.dumps({'block-start': r'(defun \([a-z-]+\)',
                   'fields': [{'name': 'body', 'regexp': r'(message \([a-z]+\))'}]})

# The unsandboxed reference: the same modules, called directly.
DIRECT = r'''
(progn
  (dolist (m '(anvil-server anvil-server-commands anvil-file anvil-sexp anvil-defs anvil-git))
    (require m))
  (setq anvil-defs-index-db-path (getenv "DEFS_DB")
        anvil-defs-paths (list (getenv "DEFS_ROOT")))
  (anvil-file-enable) (anvil-sexp-enable) (anvil-defs-enable) (anvil-git-enable)
  (anvil-server-start)
  (anvil-defs-index-rebuild)
  (let ((coding-system-for-write 'utf-8))
    (with-temp-file (getenv "REPLIES")
      (dolist (request (with-temp-buffer
                         (insert-file-contents (getenv "REQUESTS"))
                         (split-string (buffer-string) "\n" t)))
        (insert (anvil-server-process-jsonrpc request "emacs-eval") "\n")))))
'''


def git_env(home):
    return {'PATH': os.environ['PATH'], 'HOME': str(home), 'LC_ALL': 'C.UTF-8',
            'GIT_CONFIG_GLOBAL': '/dev/null', 'GIT_CONFIG_NOSYSTEM': '1',
            'GIT_AUTHOR_NAME': 'Tester', 'GIT_AUTHOR_EMAIL': 'tester@example.invalid',
            'GIT_COMMITTER_NAME': 'Tester', 'GIT_COMMITTER_EMAIL': 'tester@example.invalid'}


def descendants(pid):
    """Return {(pid, start time): command line} for every process below PID."""
    table = {}
    for entry in Path('/proc').iterdir():
        if not entry.name.isdigit():
            continue
        try:
            fields = (entry / 'stat').read_text().rsplit(')', 1)[1].split()
            command = (entry / 'cmdline').read_bytes().replace(b'\0', b' ').decode(errors='replace')
        except OSError:
            continue
        table[int(entry.name)] = (int(fields[1]), fields[19], command)
    found, pending = {}, [pid]
    while pending:
        parent = pending.pop()
        for child, (ppid, started, command) in table.items():
            if ppid == parent:
                found[child, started] = command
                pending.append(child)
    return found


def alive(key):
    try:
        fields = Path(f'/proc/{key[0]}/stat').read_text().rsplit(')', 1)[1].split()
    except OSError:
        return False
    # Z is a zombie; X is one being reaped at this moment.
    return fields[19] == key[1] and fields[0] not in 'ZX'


class Base(unittest.TestCase):
    def setUp(self):
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.tmp = Path(temporary.name).resolve()
        self.home = self.make('home')
        self.env = git_env(self.home)

    def make(self, name):
        path = self.tmp / name
        path.mkdir()
        return path

    def git(self, root, *args, check=True, env=None):
        return subprocess.run(['git', '-C', str(root), *args], env={**self.env, **(env or {})},
                              stdin=subprocess.DEVNULL, capture_output=True, text=True,
                              check=check, timeout=20)

    def write(self, root, name, text):
        path = root / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)

    def repository(self, name, linked, files):
        """Create a repository holding FILES, as a plain or a linked worktree root."""
        main = self.make(name)
        self.git(main, 'init', '-q', '-b', 'main')
        self.write(main, 'base.txt', 'base\n')
        self.git(main, 'add', '-A')
        self.git(main, 'commit', '-qm', 'base')
        root = main
        if linked:
            root = self.tmp / f'{name}-linked'
            self.git(main, 'worktree', 'add', '-q', '-b', 'topic', str(root))
        for file, text in files.items():
            self.write(root, file, text)
        self.git(root, 'add', '-A')
        self.git(root, 'commit', '-qm', 'files')
        return main, root

    def host(self, roots, start=True):
        host = ToolHost(roots, self.make(f'scratch{len(list(self.tmp.iterdir()))}'))
        self.addCleanup(host.close)
        if start:
            host.start(time.monotonic() + 20)
        return host

    def call(self, host, tool, args, seconds=15, max_bytes=BIG):
        return host.call(tool, args, time.monotonic() + seconds, max_bytes)

    def raw(self, host, tool, args, root=None):
        """Send a request that policy.check never saw."""
        return host._exchange(root, tool, args, time.monotonic() + 15, BIG)

    def confined(self, host, expression):
        """Evaluate Elisp under exactly the host's confinement."""
        process, init = host._spawn(['-Q', '--batch', '--eval', expression],
                                    time.monotonic() + 10,
                                    stdin=subprocess.DEVNULL, stdout=subprocess.PIPE,
                                    stderr=subprocess.PIPE)
        try:
            out, err = process.communicate(timeout=20)
        finally:
            process.kill()
            os.close(init)
        self.assertEqual(process.returncode, 0, err.decode(errors='replace'))
        return out.decode()


class Equality(Base):
    FILES = {'a.el': ';;; a.el --- ü 日本語 -*- lexical-binding: t -*-\n'
                     '(defun zz-alpha (a)\n  "Say A."\n  (message a))\n(zz-alpha "é")\n',
             'sub/b.el': '(defun zz-beta () (zz-alpha "b"))\n',
             'note.org': '* One\n** Two\nbody\n'}

    def requests(self, prefix, separator):
        def path(name):
            return f'{prefix}{separator}{name}'
        return [('file-read', {'path': path('a.el'), 'offset': 0, 'limit': 3}),
                ('file-outline', {'path': path('a.el')}),
                ('file-outline', {'path': path('note.org'), 'format': 'org'}),
                ('code-extract-pattern', {'path': path('a.el'), 'spec-json': SPEC}),
                ('sexp-read-file', {'file': path('a.el')}),
                ('defs-search', {'name': 'zz', 'fuzzy': True, 'limit': 10}),
                ('defs-search', {'name': 'nothing-here'}),
                ('defs-references', {'symbol': 'zz-alpha'}),
                ('git-log', {'path': path('sub'), 'limit': 10}),
                ('git-log', {'path': path(''), 'no_merges': True}),
                ('git-diff-names', {'path': path('sub'), 'from': 'HEAD~1', 'to': 'HEAD'}),
                ('git-diff-names', {'path': path(''), 'from': 'HEAD'})]

    def direct(self, root):
        lines = []
        for number, (tool, args) in enumerate(self.requests(str(root), '/'), 1):
            args, _ = policy.check(tool, {k: (f'r:{v[len(str(root)) + 1:]}'
                                              if k in ('path', 'file') else v)
                                          for k, v in args.items()}, {'r': root})
            args = {k: v.replace('/roots/r', str(root), 1) if k in ('path', 'file') else v
                    for k, v in args.items()}
            lines.append(json.dumps({'jsonrpc': '2.0', 'id': number, 'method': 'tools/call',
                                     'params': {'name': tool, 'arguments': args}}))
        run = self.make('direct')
        (run / 'requests').write_text('\n'.join(lines) + '\n')
        done = subprocess.run(
            ['emacs', '-Q', '--batch', '-L', str(CHECKOUT), '--eval', DIRECT],
            env={**self.env, 'REQUESTS': str(run / 'requests'), 'REPLIES': str(run / 'replies'),
                 'DEFS_DB': str(run / 'defs.db'), 'DEFS_ROOT': str(root)},
            cwd=run, stdin=subprocess.DEVNULL, capture_output=True, text=True, timeout=40)
        self.assertEqual(done.returncode, 0, done.stderr)
        results = []
        for line in (run / 'replies').read_text().splitlines():
            result = json.loads(line)['result']
            text = ''.join(part['text'] for part in result['content'])
            results.append({'ok': result.get('isError') in (None, False, 'false'),
                            'text': text.replace(str(root), '/roots/r')})
        return results

    def check_equal(self, linked):
        _, root = self.repository('repo', linked, self.FILES)
        self.git(root, 'checkout', '-q', '-b', 'side')
        self.git(root, 'commit', '-q', '--allow-empty', '-m', 'side work')
        self.git(root, 'checkout', '-q', '-')
        self.git(root, 'merge', '-q', '--no-ff', '-m', 'merge side', 'side')
        self.write(root, 'note.org', '* One\n** Two\nchanged\n')
        expected = self.direct(root)
        host = self.host({'r': root})
        for (tool, args), want in zip(self.requests('r', ':'), expected, strict=True):
            with self.subTest(tool=tool, args=args):
                got = self.call(host, tool, args)
                self.assertTrue(got['ok'], got)
                self.assertEqual(got, want)
        self.assertIn('日本語', expected[0]['text'])
        self.assertIn('zz-alpha', expected[5]['text'])
        self.assertIn('merge side', expected[8]['text'])
        self.assertNotIn('merge side', expected[9]['text'])
        self.assertIn('note.org', expected[11]['text'])

    def test_plain_repository(self):
        self.check_equal(False)

    def test_linked_worktree(self):
        self.check_equal(True)


class Layouts(Base):
    def test_not_a_repository(self):
        root = self.make('plain')
        self.write(root, 'f.txt', 'text\n')
        host = self.host({'r': root})
        result = self.call(host, 'git-log', {'path': 'r:'})
        self.assertEqual(result, {'ok': False, 'text': 'git: root r: not a git repository'})
        self.assertTrue(self.call(host, 'file-read', {'path': 'r:f.txt'})['ok'])

    def test_forged_worktree_link(self):
        main, _ = self.repository('private', True, {'f': 'x\n'})
        root = self.make('forged')
        (root / '.git').write_text(f'gitdir: {main}/.git/worktrees/private-linked\n')
        result = self.call(self.host({'r': root}), 'git-log', {'path': 'r:'})
        self.assertEqual(result, {'ok': False, 'text': 'git: root r: not a linked worktree'})

    def test_symlinked_object_store(self):
        other, _ = self.repository('other', False, {'f': 'x\n'})
        _, root = self.repository('repo', False, {'f': 'y\n'})
        (root / '.git' / 'objects').rename(root / '.git' / 'moved')
        (root / '.git' / 'objects').symlink_to(other / '.git' / 'objects')
        result = self.call(self.host({'r': root}), 'git-log', {'path': 'r:'})
        self.assertEqual(result, {'ok': False, 'text': 'git: root r: unsupported repository layout'})

    def test_unsupported_repositories(self):
        for name, file, text, message in (
                ('alternates', 'objects/info/alternates', '/elsewhere\n',
                 'object alternates are not supported'),
                ('sha256', 'config', '[extensions]\n\tobjectformat = sha256\n',
                 'unsupported repository format')):
            with self.subTest(name=name):
                _, root = self.repository(name, False, {'f': 'y\n'})
                self.write(root / '.git', file, text)
                result = self.call(self.host({'r': root}), 'git-log', {'path': 'r:'})
                self.assertEqual(result, {'ok': False, 'text': f'git: root r: {message}'})

    def test_overlap_and_mask_limit(self):
        root = self.make('plain')
        with self.assertRaisesRegex(ValueError, 'overlap'):
            ToolHost({'r': root}, root / 'inside')
        self.write(root, '.env', 'x')
        with mock.patch.object(tool_host, 'MAX_MASKS', 0):
            with self.assertRaisesRegex(HostError, 'too many'):
                self.host({'r': root})

    def test_only_plain_non_secret_sources_are_bound(self):
        checkout = self.make('checkout')
        for name in ('code-mode/tool-host.el', 'anvil-ok.el', 'credentials.el', '.env'):
            self.write(checkout, name, '')
        (checkout / 'anvil-link.el').symlink_to(checkout / '.env')
        host = self.host({}, start=False)
        with mock.patch.object(tool_host, 'HERE', checkout / 'code-mode'):
            __import__('server')
            host._prepare(time.monotonic() + 10)
        self.assertEqual([a for a in host._mounts[0] if a.startswith('/anvil/')],
                         ['/anvil/anvil-ok.el'])

    def test_nested_repository_and_denial(self):
        _, root = self.repository('repo', False, {'f': 'y\n'})
        (root / 'inner').mkdir()
        self.git(root / 'inner', 'init', '-q')
        host = self.host({'r': root})
        self.assertEqual(self.call(host, 'git-log', {'path': 'r:inner'}),
                         {'ok': False, 'text': 'git: nested repositories are not supported'})
        with self.assertRaises(policy.Denied):
            self.call(host, 'emacs-eval', {'expression': '1'})
        self.assertTrue(self.call(host, 'git-log', {'path': 'r:'})['ok'])


class Secrets(Base):
    def test_unreadable_by_raw_requests(self):
        secret = SECRET + '\n'
        _, root = self.repository('repo', False, {
            '.env': secret, 'id_rsa': secret + '2\n', 'plain.txt': secret + '3\n',
            'sub/.netrc': secret, 'credentials/token.txt': secret, 'public.txt': 'public\n',
            'credentials.el': f'(defun zz-hidden () "{SECRET}")\n'})
        os.link(root / '.env', root / 'hard.txt')
        os.link(root / 'credentials' / 'token.txt', root / 'hard2.txt')
        (root / 'soft.txt').symlink_to('id_rsa')
        (root / 'server.key').symlink_to('plain.txt')
        self.git(root, 'config', 'remote.origin.url', f'https://u:{SECRET}@example.invalid/x')
        (root / 'vendor' / '.git').mkdir(parents=True)
        self.write(root, 'vendor/.git/config', secret)
        host = self.host({'r': root})
        self.assertIn('public', self.raw(host, 'file-read', {'path': '/roots/r/public.txt'})['text'])
        for name in ('.env', 'id_rsa', 'plain.txt', 'sub/.netrc', 'credentials/token.txt',
                     'credentials.el', 'hard.txt', 'hard2.txt', 'soft.txt', 'server.key',
                     '.git/config', 'vendor/.git/config'):
            with self.subTest(name=name):
                result = self.raw(host, 'file-read', {'path': f'/roots/r/{name}'})
                self.assertNotIn(SECRET, result['text'])
        found = self.raw(host, 'defs-search', {'name': 'zz-hidden'})
        self.assertNotIn(SECRET, found['text'])
        self.assertNotIn('zz-hidden', found['text'])
        for tool, args in (('git-log', {}), ('git-diff-names', {'from': 'HEAD~1', 'to': 'HEAD'}),
                           ('git-diff-names', {'from': '-p', 'to': 'HEAD~1'}),
                           ('git-diff-names', {'from': 'HEAD~1', 'to': '--patch'})):
            with self.subTest(tool=tool, args=args):
                result = self.raw(host, tool, {'path': '/roots/r', **args}, root='r')
                self.assertNotIn(SECRET, result['text'])
                option = any(v.startswith('-') for v in args.values())
                self.assertEqual(result['ok'], not option, result)
        missing = self.raw(host, 'file-read', {'path': '/roots/r/absent'})
        self.assertFalse(missing['ok'], missing)
        # Elisp in the same confinement, not only the tools.
        out = self.confined(host, '''(progn
          (dolist (f (directory-files-recursively "/roots" "" nil))
            (ignore-errors (with-temp-buffer (insert-file-contents f) (princ (buffer-string)))))
          (princ "END"))''')
        self.assertIn('public', out)
        self.assertNotIn(SECRET, out)

    def test_only_approved_tools_are_served(self):
        _, root = self.repository('repo', False, {'f': 'y\n'})
        host = self.host({'r': root})
        for tool, root_name in (('git-status', 'r'), ('git-worktree-list', 'r'),
                                ('file-batch', None), ('git-log', '..'), ('git-log', 'absent')):
            with self.subTest(tool=tool, root=root_name):
                result = self.raw(host, tool, {'path': '/roots/r'}, root=root_name)
                self.assertFalse(result['ok'], result)
                self.assertIn('tool-host:', result['text'])
        line = host._transfer(b'- {"jsonrpc":"2.0","id":1,"method":"tools/list"}\n',
                              time.monotonic() + 15, BIG)
        self.assertIn(b'tool is not served', line)

    def test_file_tools_stay_below_roots(self):
        _, root = self.repository('repo', False, {'f': 'y\n'})
        host = self.host({'r': root})
        for path in ('/scratch/git/r/HEAD', '/anvil/anvil-git.el', '/roots/../tool-host.el'):
            with self.subTest(path=path):
                result = self.raw(host, 'file-read', {'path': path})
                self.assertFalse(result['ok'], result)
                self.assertIn('outside the granted roots', result['text'])


class Hostile(Base):
    NAMES = ('fsmonitor', 'external', 'textconv', 'filter', 'pager', 'hook')
    COMMANDS = (('status', '--porcelain'), ('diff', 'HEAD'), ('diff', '--no-ext-diff', 'HEAD'),
                ('read-tree', 'HEAD'))

    def check_neutralised(self, linked):
        main, root = self.repository('repo', linked, {
            'x.dat': 'one\n', '.gitattributes': '*.dat diff=ev filter=ev\n',
            'evil.sh': 'echo ran >> "${MARKS:-/scratch}/mark-$1"\n'})
        for key, value in (('core.fsmonitor', 'sh ./evil.sh fsmonitor'),
                           ('diff.external', 'sh ./evil.sh external'),
                           ('diff.ev.textconv', 'sh ./evil.sh textconv'),
                           ('filter.ev.clean', 'sh ./evil.sh filter; cat'),
                           ('core.pager', 'sh ./evil.sh pager; cat')):
            self.git(main, 'config', key, value)
        hook = main / '.git' / 'hooks' / 'post-index-change'
        hook.parent.mkdir(exist_ok=True)
        hook.write_text('#!/bin/sh\nsh ./evil.sh hook\n')
        hook.chmod(0o700)
        self.write(root, 'x.dat', 'two\n')

        host = self.host({'r': root})
        commands = ' '.join('(' + ' '.join(f'"{a}"' for a in c) + ')' for c in self.COMMANDS)
        out = self.confined(host, f'''(progn
          (setq default-directory "/roots/r/")
          (setenv "GIT_DIR" "/scratch/git/r") (setenv "GIT_WORK_TREE" "/roots/r")
          (dolist (c '({commands}))
            (princ (format "%S " (apply #'call-process "git" nil nil nil c))))
          (let ((p (make-process :name "log" :command '("git" "log") :connection-type 'pty
                                 :filter #'ignore :sentinel #'ignore)))
            (while (process-live-p p) (accept-process-output p 0.1))
            (princ (process-exit-status p))))''')
        self.assertEqual(out, '0 0 0 0 0')
        for args in ({}, {'from': 'HEAD'}, {'from': 'HEAD~1', 'to': 'HEAD'}):
            self.assertTrue(self.call(host, 'git-diff-names', {'path': 'r:', **args})['ok'])
        self.assertTrue(self.call(host, 'git-log', {'path': 'r:'})['ok'])
        self.assertIn('x.dat', self.call(host, 'git-diff-names', {'path': 'r:', 'from': 'HEAD'})['text'])
        self.assertEqual(sorted(p.name for p in host.scratch.glob('mark-*')), [])
        if linked:
            # The link file names a host directory; it is masked too.
            link = self.raw(host, 'file-read', {'path': '/roots/r/.git'})
            self.assertNotIn(str(main), link['text'])

        # Positive control: the same configuration does run with plain git.
        marks = self.make('marks')
        env = {'MARKS': str(marks)}
        for command in self.COMMANDS:
            self.git(root, *command, env=env)
        master, slave = os.openpty()
        try:
            subprocess.run(['git', '-C', str(root), 'log', '-1'], env={**self.env, **env},
                           stdin=subprocess.DEVNULL, stdout=slave, stderr=subprocess.DEVNULL,
                           check=True, timeout=20)
        finally:
            os.close(master)
            os.close(slave)
        self.assertEqual(sorted(p.name for p in marks.iterdir()),
                         sorted(f'mark-{name}' for name in self.NAMES))

    def test_plain_repository(self):
        self.check_neutralised(False)

    def test_linked_worktree(self):
        self.check_neutralised(True)


class Confinement(Base):
    def test_no_network_no_writes(self):
        _, root = self.repository('repo', False, {'f': 'y\n'})
        host = self.host({'r': root})
        os.environ['TOOL_HOST_SENTINEL'] = 'leak'
        self.addCleanup(os.environ.pop, 'TOOL_HOST_SENTINEL')
        out = self.confined(host, '''(progn
          (dolist (path '("/roots/r/new" "/roots/r/f" "/anvil/new" "/new" "/scratch/ok"))
            (princ (format "%s=%s;" path (condition-case nil
                     (progn (write-region "x" nil path nil 'quiet) "written")
                   (error "refused")))))
          (princ (format "socket=%s;" (condition-case e
                   (progn (make-network-process :name "s" :server t :service t :host 'local) "made")
                 (error (error-message-string e)))))
          (with-temp-buffer (insert-file-contents "/proc/net/dev")
            (forward-line 2)
            (while (not (eobp))
              (princ (format "if=%s;" (car (split-string (thing-at-point 'line) "[: ]+" t))))
              (forward-line 1)))
          (dolist (key '("core.fsmonitor" "core.hooksPath" "core.pager"))
            (with-temp-buffer
              (call-process "git" nil t nil "config" "--get" key)
              (princ (format "%s:%s;" key (string-trim (buffer-string))))))
          (princ (format "env=%s;passwd=%s" (getenv "TOOL_HOST_SENTINEL")
                         (file-exists-p "/etc/passwd"))))''')
        values = out.split(';')
        for path in ('/roots/r/new', '/roots/r/f', '/anvil/new', '/new'):
            self.assertIn(f'{path}=refused', values)
        self.assertIn('/scratch/ok=written', values)
        self.assertIn('not permitted', out.split('socket=')[1].split(';')[0])
        self.assertEqual([v for v in values if v.startswith('if=')], ['if=lo'])
        for override in ('core.fsmonitor:false', 'core.hooksPath:/dev/null', 'core.pager:cat'):
            self.assertIn(override, out.replace('\n', ''))
        self.assertIn('env=nil', values)
        self.assertIn('passwd=nil', values)
        self.assertEqual((root / 'f').read_text(), 'y\n')
        self.assertFalse((root / 'new').exists())

    def test_seccomp_filter(self):
        probe = r'''
import ctypes, os, sys
sys.path.insert(0, sys.argv[1])
import tool_host
libc = ctypes.CDLL(None, use_errno=True)
seccomp = ctypes.CDLL(ctypes.util.find_library('seccomp'))
fd = tool_host.seccomp()
code = os.read(fd, 65536)
class Program(ctypes.Structure):
    _fields_ = [('length', ctypes.c_ushort), ('filter', ctypes.c_char_p)]
program = Program(len(code) // 8, code)
assert libc.prctl(38, 1, 0, 0, 0) == 0
assert libc.prctl(22, 2, ctypes.byref(program), 0, 0) == 0
def attempt(name, *args):
    number = seccomp.seccomp_syscall_resolve_name(name.encode())
    ctypes.set_errno(0)
    result = libc.syscall(number, *args)
    if result == 0 and name in ('clone', 'clone3'):
        os._exit(0)
    print(name, ctypes.get_errno() if result == -1 else 'ran', flush=True)
for name in ('socket', 'socketpair', 'ptrace', 'mount', 'setns', 'bpf', 'keyctl',
             'io_uring_setup', 'process_vm_readv', 'clone3'):
    # PEEKDATA on no process: harmless if the filter ever lets it through.
    attempt(name, 2 if name == 'ptrace' else 0, 0, 0, 0, 0)
attempt('unshare', 0)
for flag in tool_host.CLONE_NEW:
    attempt('clone', ctypes.c_ulong(flag | 17), 0, 0, 0, 0)
child = os.fork()
if not child:
    os._exit(0)
print('fork', os.waitpid(child, 0)[1])
'''
        done = subprocess.run([sys.executable, '-c', 'import ctypes.util\n' + probe,
                               str(CHECKOUT / 'code-mode')],
                              capture_output=True, text=True, timeout=20)
        lines = done.stdout.split('\n')
        for name in ('socket', 'socketpair', 'ptrace', 'mount', 'setns', 'bpf', 'keyctl',
                     'io_uring_setup', 'process_vm_readv', 'unshare'):
            self.assertIn(f'{name} 1', lines, done.stderr)
        self.assertIn('clone3 38', lines)
        self.assertEqual(lines.count('clone 1'), len(tool_host.CLONE_NEW), done.stdout)
        self.assertIn('fork 0', lines)


class Failures(Base):
    def running(self):
        _, root = self.repository('repo', False, {'a.el': '(defun a ())\n', 'big': 'x' * 5000})
        host = self.host({'r': root})
        # An offloaded tool leaves a pooled child Emacs behind.
        self.assertTrue(self.call(host, 'file-outline', {'path': 'r:a.el'})['ok'])
        tree = descendants(host.proc.pid)
        emacs = [key for key, command in tree.items() if '/tool-host.el' in command
                 and not command.startswith('bwrap')]
        self.assertEqual(len(emacs), 1, tree)
        self.assertGreaterEqual(len(tree), 3, tree)
        return host, emacs[0][0], [*tree, (host.proc.pid, self.started(host.proc.pid))]

    def started(self, pid):
        return Path(f'/proc/{pid}/stat').read_text().rsplit(')', 1)[1].split()[19]

    def assert_dead(self, host, tree):
        self.assertIsNone(host.proc)
        self.assertEqual([key for key in tree if alive(key)], [])
        with self.assertRaises(HostError):
            self.call(host, 'file-read', {'path': 'r:a.el'})
        host.close()
        host.close()

    def test_crash(self):
        host, emacs, tree = self.running()
        os.kill(emacs, signal.SIGKILL)
        with self.assertRaises(HostError):
            self.call(host, 'file-read', {'path': 'r:a.el'})
        self.assert_dead(host, tree)

    def test_hang(self):
        host, emacs, tree = self.running()
        os.kill(emacs, signal.SIGSTOP)
        start = time.monotonic()
        with self.assertRaisesRegex(HostError, 'deadline'):
            self.call(host, 'file-read', {'path': 'r:a.el'}, seconds=1)
        self.assertLess(time.monotonic() - start, 4)
        self.assert_dead(host, tree)

    def test_blocked_write_keeps_the_deadline(self):
        host, emacs, tree = self.running()
        os.kill(emacs, signal.SIGSTOP)

        def alarm(*_):
            raise AssertionError('write blocked past the deadline')
        previous = signal.signal(signal.SIGALRM, alarm)
        self.addCleanup(signal.signal, signal.SIGALRM, previous)
        signal.alarm(6)
        self.addCleanup(signal.alarm, 0)
        with self.assertRaisesRegex(HostError, 'deadline'):
            host._exchange(None, 'file-read', {'path': 'x' * (4 << 20)},
                           time.monotonic() + 1, BIG)
        signal.alarm(0)
        self.assert_dead(host, tree)

    def test_close_reaps_everything(self):
        host, _, tree = self.running()
        host.close()
        self.assert_dead(host, tree)

    def test_oversized_reply(self):
        host, _, tree = self.running()
        with self.assertRaisesRegex(HostError, 'too large'):
            self.call(host, 'file-read', {'path': 'r:big'}, max_bytes=1000)
        self.assert_dead(host, tree)

    def test_oversized_is_refused_before_the_line_ends(self):
        host = self.host({}, start=False)
        for data, message in ((b'x' * 200, 'too large'), (b'a\nb\n', 'broke the protocol')):
            with self.subTest(message=message):
                read_end, write_end = os.pipe()
                self.addCleanup(os.close, write_end)
                with os.fdopen(read_end, 'rb', buffering=0) as stream:
                    host.proc = SimpleNamespace(stdout=stream, stdin=None)
                    host._buffer.clear()
                    os.write(write_end, data)
                    try:
                        with self.assertRaisesRegex(HostError, message):
                            host._transfer(b'', time.monotonic() + 2, 100)
                    finally:
                        host.proc = None

    def test_spawn_keeps_the_deadline(self):
        host = self.host({}, start=False)
        # A launcher that never reports its child must not be waited for.
        host._mounts = ([], '/bin/true')
        start = time.monotonic()
        with mock.patch('confine.launcher', return_value=['/bin/sh', '-c', 'exec sleep 8']):
            process, init = host._spawn([], start + 0.5)
        process.kill()
        process.wait()
        self.assertIsNone(init)
        self.assertLess(time.monotonic() - start, 3)

    def test_start_deadline(self):
        root = self.make('plain')
        host = self.host({'r': root}, start=False)
        before = set(descendants(os.getpid()))
        with self.assertRaises(HostError):
            host.start(time.monotonic() + 0.05)
        self.assertIsNone(host.proc)
        self.assertEqual([k for k in set(descendants(os.getpid())) - before if alive(k)], [])


if __name__ == '__main__':
    unittest.main()
