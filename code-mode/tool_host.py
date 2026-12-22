"""Run the approved MCP tools in one confined batch Emacs.

ToolHost(roots, scratch) takes export-checked, resolved directories.  call()
runs policy.check itself and builds the request itself.  Protections here are
the mounts (masked secrets and repository metadata, a synthetic git directory),
the seccomp filter and the deadline on every read and write.
"""
import ctypes
import ctypes.util
import json
import os
from pathlib import Path
import re
import resource
import selectors
import shutil
import signal
import stat
import subprocess
import sys
import time

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import confine  # noqa: E402
import policy  # noqa: E402

# Git reads only the synthetic directory; these also cover a repository that
# appears below a root after the masks were computed.
GIT_OVERRIDES = (('core.fsmonitor', 'false'), ('core.hooksPath', '/dev/null'),
                 ('core.pager', 'cat'))
GIT_CONFIG = '[core]\n\trepositoryformatversion = 0\n\tbare = false\n'
DENIED_SYSCALLS = (
    'socket', 'socketpair', 'ptrace', 'mount', 'umount2', 'pivot_root', 'open_tree',
    'move_mount', 'fsopen', 'fsconfig', 'fsmount', 'fspick', 'mount_setattr',
    'unshare', 'setns', 'bpf', 'keyctl', 'add_key', 'request_key', 'io_uring_setup',
    'io_uring_enter', 'io_uring_register', 'process_vm_readv', 'process_vm_writev')
# CLONE_NEWNS, CGROUP, UTS, IPC, USER, PID, NET
CLONE_NEW = (0x20000, 0x2000000, 0x4000000, 0x8000000, 0x10000000, 0x20000000, 0x40000000)
MAX_MASKS = 4000


class HostError(RuntimeError):
    """The host crashed, hung or broke the protocol.  It is dead afterwards."""


class _Compare(ctypes.Structure):
    _fields_ = [('arg', ctypes.c_uint), ('op', ctypes.c_int),
                ('datum_a', ctypes.c_uint64), ('datum_b', ctypes.c_uint64)]


def seccomp():
    """Return an fd holding the host's filter: processes yes, kernel APIs no."""
    lib = ctypes.CDLL(ctypes.util.find_library('seccomp'), use_errno=True)
    lib.seccomp_init.restype = ctypes.c_void_p
    lib.seccomp_init.argtypes = [ctypes.c_uint32]
    lib.seccomp_syscall_resolve_name.argtypes = [ctypes.c_char_p]
    lib.seccomp_rule_add_array.argtypes = [
        ctypes.c_void_p, ctypes.c_uint32, ctypes.c_int, ctypes.c_uint,
        ctypes.POINTER(_Compare)]
    lib.seccomp_export_bpf.argtypes = [ctypes.c_void_p, ctypes.c_int]
    lib.seccomp_release.argtypes = [ctypes.c_void_p]
    context = lib.seccomp_init(0x7fff0000)
    if not context:
        raise HostError('seccomp unavailable')
    fd = os.memfd_create('tool-host-policy')

    def rule(name, error, compare=None):
        number = lib.seccomp_syscall_resolve_name(name.encode())
        if number >= 0 and lib.seccomp_rule_add_array(
                context, 0x50000 | error, number, 1 if compare else 0,
                ctypes.byref(compare) if compare else None) != 0:
            raise HostError('seccomp rule failed')

    try:
        for name in DENIED_SYSCALLS:
            rule(name, 1)
        # glibc falls back to clone, whose flags the filter can see.
        rule('clone3', 38)
        for flag in CLONE_NEW:
            rule('clone', 1, _Compare(0, 7, flag, flag))  # SCMP_CMP_MASKED_EQ
        if lib.seccomp_export_bpf(context, fd) != 0:
            raise HostError('seccomp export failed')
        os.lseek(fd, 0, 0)
        return fd
    except BaseException:
        os.close(fd)
        raise
    finally:
        lib.seccomp_release(context)


def _limits():
    resource.setrlimit(resource.RLIMIT_AS, (8388608 * 1024,) * 2)
    resource.setrlimit(resource.RLIMIT_CPU, (60, 60))
    # The defs index of a mid-sized checkout already passes 64 MiB.
    resource.setrlimit(resource.RLIMIT_FSIZE, (512 * 1024 * 1024,) * 2)
    resource.setrlimit(resource.RLIMIT_CORE, (0, 0))
    os.umask(0o077)


def _plain(path, directory=False):
    """True when PATH exists with the wanted type and no symlink on the way."""
    try:
        mode = os.lstat(path).st_mode
    except OSError:
        return False
    return (os.path.realpath(path) == str(path)
            and (stat.S_ISDIR(mode) if directory else stat.S_ISREG(mode)))


def _git_layout(root):
    """Return (per-worktree gitdir, common dir) for ROOT, or raise ValueError."""
    dot = root / '.git'
    if _plain(dot, True):
        gitdir = common = dot
    elif _plain(dot):
        text = dot.read_text(errors='replace')
        if not text.startswith('gitdir: '):
            raise ValueError('unrecognised .git file')
        gitdir = Path(os.path.realpath(root / text[8:].strip()))
        # A linked worktree is COMMON/worktrees/NAME, linking back to ROOT.
        common = gitdir.parent.parent
        try:
            back = (gitdir / 'gitdir').read_text().strip()
            commondir = (gitdir / 'commondir').read_text().strip()
        except (OSError, UnicodeError):
            raise ValueError('not a linked worktree') from None
        if (gitdir.parent.name != 'worktrees'
                or os.path.realpath(gitdir / commondir) != str(common)
                or os.path.realpath(gitdir / back) != str(dot)):
            raise ValueError('not a linked worktree')
    else:
        raise ValueError('not a git repository')
    if not (_plain(gitdir / 'HEAD') and _plain(common / 'objects', True)
            and _plain(common / 'refs', True)):
        raise ValueError('unsupported repository layout')
    for name in ('packed-refs', 'shallow'):
        if os.path.lexists(common / name) and not _plain(common / name):
            raise ValueError('unsupported repository layout')
    if os.path.lexists(common / 'objects' / 'info' / 'alternates'):
        raise ValueError('object alternates are not supported')
    if _plain(common / 'config') and re.search(
            r'(?im)^\s*(objectformat|refstorage)\s*=',
            (common / 'config').read_text(errors='replace')):
        raise ValueError('unsupported repository format')
    return gitdir, common


class ToolHost:
    def __init__(self, roots, scratch):
        self.roots = {}
        for name, path in roots.items():
            if not re.fullmatch(r'[A-Za-z0-9_-]{1,64}', name):
                raise ValueError('invalid root name')
            self.roots[name] = Path(os.path.realpath(path))
        self.scratch = Path(os.path.realpath(scratch))
        for root in self.roots.values():
            if root == self.scratch or root in self.scratch.parents or self.scratch in root.parents:
                raise ValueError('scratch and roots must not overlap')
        self.proc = self._init = None
        self._buffer = bytearray()
        self._dead = False
        self._sequence = 0
        self._mounts = None
        self._no_git = {}

    # -- mounts -------------------------------------------------------------

    def _walk(self, deadline):
        """Yield (path, lstat, hidden_by) for everything below the roots.

        hidden_by is the outermost directory that must be masked, or None."""
        def fail(error):
            raise HostError('cannot inspect a root') from error

        for root in self.roots.values():
            hidden = {}
            for base, dirs, files in os.walk(root, onerror=fail, followlinks=False):
                if time.monotonic() > deadline:
                    raise HostError('deadline passed while inspecting roots')
                base = Path(base)
                cover = hidden.get(base)
                if cover is None and (
                        (base != root and (base.name.lower() == '.git'
                                           or policy.is_secret(base.name)))
                        or ('HEAD' in files and 'objects' in dirs)):
                    cover = base
                    yield base, os.lstat(base), base
                for name in dirs + files:
                    path = base / name
                    mode = os.lstat(path)
                    if stat.S_ISDIR(mode.st_mode):
                        if cover is not None:
                            hidden[path] = cover
                    else:
                        yield path, mode, cover

    def _masks(self, deadline):
        """Return bwrap arguments hiding secrets and repository metadata."""
        inodes, directories, files, others = set(), set(), set(), []

        def inside(path):
            return [(name, path.relative_to(root)) for name, root in self.roots.items()
                    if path == root or root in path.parents]

        for path, mode, cover in self._walk(deadline):
            secret = policy.is_secret(path.name)
            if cover is not None:
                directories.add(cover)
            if stat.S_ISLNK(mode.st_mode):
                if secret:
                    target = Path(os.path.realpath(path))
                    if inside(target) and target.is_dir():
                        directories.add(target)
                    elif inside(target) and target.is_file():
                        files.add(target)
                        found = os.stat(target)
                        inodes.add((found.st_dev, found.st_ino))
            elif stat.S_ISREG(mode.st_mode):
                key = (mode.st_dev, mode.st_ino)
                # Repository metadata is hidden but is not itself a secret.
                if secret or (cover is not None and policy.is_secret(cover.name)):
                    inodes.add(key)
                if cover is None:
                    if secret or path.name.lower() == '.git':
                        files.add(path)
                    elif mode.st_nlink > 1:
                        others.append((path, key))
        files.update(path for path, key in others if key in inodes)

        def covered(path):
            return any(parent in directories for parent in path.parents)

        args = []
        for path in sorted(directories):
            if not covered(path):
                for name, relative in inside(path):
                    target = str(Path('/roots', name) / relative)
                    args += ['--tmpfs', target, '--remount-ro', target]
        for path in sorted(files):
            if not covered(path) and path not in directories:
                for name, relative in inside(path):
                    args += ['--ro-bind', str(self.scratch / 'empty'),
                             str(Path('/roots', name) / relative)]
        if len(args) > 4 * MAX_MASKS:
            raise HostError('too many protected files')
        return args

    def _git_dir(self, name, root):
        """Build ROOT's synthetic git directory; return the binds it needs."""
        gitdir, common = _git_layout(root)
        target = self.scratch / 'git' / name
        target.mkdir(parents=True)
        (target / 'config').write_text(GIT_CONFIG)
        for source in ('HEAD', 'index'):
            if _plain(gitdir / source):
                fd = os.open(gitdir / source, os.O_RDONLY | os.O_NOFOLLOW)
                with os.fdopen(fd, 'rb') as src, (target / source).open('wb') as dst:
                    shutil.copyfileobj(src, dst)
                # Git compares index and file times to detect racy changes.
                times = os.lstat(gitdir / source)
                os.utime(target / source, ns=(times.st_atime_ns, times.st_mtime_ns))
        binds = []
        for part in ('objects', 'refs', 'packed-refs', 'shallow'):
            if os.path.lexists(common / part):
                mounted = f'/gitdata/{name}/{part}'
                binds += ['--ro-bind', str(common / part), mounted]
                (target / part).symlink_to(mounted)
        return binds

    def _prepare(self, deadline):
        from server import emacs_runtime
        if not self.scratch.is_dir():
            raise HostError('scratch is missing')
        for name in ('git', 'home', 'tmp'):
            shutil.rmtree(self.scratch / name, ignore_errors=True)
        for name in ('git', 'home', 'tmp'):
            (self.scratch / name).mkdir(mode=0o700)
        for name in ('empty', 'defs.db', 'defs.db-wal', 'defs.db-shm'):
            (self.scratch / name).unlink(missing_ok=True)
        (self.scratch / 'empty').touch(mode=0o400)
        emacs = Path(shutil.which('emacs') or '/unavailable-emacs').resolve()
        env = {'HOME': '/scratch/home', 'TMPDIR': '/scratch/tmp', 'LC_ALL': 'C.UTF-8',
               'PATH': '/usr/bin', 'SHELL': '/bin/sh', 'GIT_CONFIG_NOSYSTEM': '1',
               'GIT_CONFIG_GLOBAL': '/dev/null', 'GIT_ATTR_NOSYSTEM': '1',
               'GIT_TERMINAL_PROMPT': '0', 'GIT_OPTIONAL_LOCKS': '0',
               'GIT_CONFIG_COUNT': str(len(GIT_OVERRIDES))}
        for number, (key, value) in enumerate(GIT_OVERRIDES):
            env[f'GIT_CONFIG_KEY_{number}'] = key
            env[f'GIT_CONFIG_VALUE_{number}'] = value
        args = [*confine.launcher(), '--die-with-parent', '--new-session',
                '--cap-drop', 'ALL', '--clearenv']
        for key, value in env.items():
            args += ['--setenv', key, value]
        args += ['--ro-bind', '/usr/lib', '/usr/lib', '--symlink', 'usr/lib', '/lib',
                 '--ro-bind', '/usr/lib64', '/usr/lib64', '--symlink', 'usr/lib64', '/lib64',
                 '--ro-bind', '/usr/bin/git', '/usr/bin/git',
                 '--ro-bind', os.path.realpath('/bin/sh'), '/usr/bin/sh',
                 '--symlink', 'usr/bin', '/bin', *emacs_runtime(emacs),
                 '--ro-bind', str(HERE / 'tool-host.el'), '/tool-host.el']
        # Only the Lisp sources: the checkout may hold secrets or lie in a root.
        for source in sorted(HERE.parent.glob('*.el')):
            if _plain(source) and not policy.is_secret(source.name):
                args += ['--ro-bind', str(source), f'/anvil/{source.name}']
        args += ['--dir', '/roots']
        for name, root in self.roots.items():
            args += ['--ro-bind', str(root), f'/roots/{name}']
        args += self._masks(deadline)
        self._no_git = {}
        for name, root in self.roots.items():
            try:
                args += self._git_dir(name, root)
            except ValueError as error:
                self._no_git[name] = str(error)
        args += ['--bind', str(self.scratch), '/scratch', '--chdir', '/scratch',
                 '--dev', '/dev', '--proc', '/proc', '--remount-ro', '/']
        self._mounts = (args, str(emacs))

    def _spawn(self, emacs_args, deadline, **streams):
        """Start Emacs under the host confinement.  Return (process, init pidfd)."""
        args, emacs = self._mounts
        policy_fd = seccomp()
        read_end, write_end = os.pipe()
        try:
            command = [*args, '--seccomp', str(policy_fd), '--info-fd', str(write_end),
                       emacs, *emacs_args]
            process = subprocess.Popen(command, start_new_session=True, env={},
                                       pass_fds=(policy_fd, write_end),
                                       preexec_fn=_limits, **streams)
        finally:
            os.close(policy_fd)
            os.close(write_end)
        init = None
        try:
            with selectors.DefaultSelector() as selector:
                selector.register(read_end, selectors.EVENT_READ)
                info = b''
                while (not info.rstrip().endswith(b'}')
                       and selector.select(max(0, deadline - time.monotonic()))):
                    data = os.read(read_end, 4096)
                    if not data:
                        break
                    info += data
            # The pid namespace's init exits only after all its members have.
            init = os.pidfd_open(json.loads(info)['child-pid'])
        except (ValueError, KeyError, OSError):
            pass  # bwrap failed during setup; the caller sees end of file
        finally:
            os.close(read_end)
        return process, init

    # -- protocol -------------------------------------------------------------

    def start(self, deadline):
        if self.proc is not None or self._dead:
            raise HostError('tool host cannot be restarted')
        try:
            self._prepare(deadline)
            with (self.scratch / 'stderr').open('wb') as errors:
                self.proc, self._init = self._spawn(
                    ['-Q', '--batch', '-L', '/anvil', '-l', '/tool-host.el',
                     '-f', 'tool-host-run'], deadline,
                    stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=errors)
            os.set_blocking(self.proc.stdin.fileno(), False)
            os.set_blocking(self.proc.stdout.fileno(), False)
            if self._transfer(b'', deadline, 64) != b'ready':
                raise HostError('tool host did not start')
        except HostError:
            self.close()
            raise
        except (OSError, RuntimeError, subprocess.SubprocessError) as error:
            self.close()
            raise HostError('tool host is unavailable') from error

    def _transfer(self, data, deadline, max_bytes):
        """Write DATA and read one line, never blocking past DEADLINE."""
        pending = memoryview(data)
        with selectors.DefaultSelector() as selector:
            selector.register(self.proc.stdout, selectors.EVENT_READ)
            if pending:
                selector.register(self.proc.stdin, selectors.EVENT_WRITE)
            while True:
                remaining = deadline - time.monotonic()
                if remaining <= 0:
                    raise HostError('tool host deadline exceeded')
                for key, _ in selector.select(remaining):
                    if key.fileobj is self.proc.stdin:
                        try:
                            pending = pending[os.write(key.fd, pending[:65536]):]
                        except BlockingIOError:
                            continue
                        except OSError:
                            raise HostError('tool host exited') from None
                        if not pending:
                            selector.unregister(self.proc.stdin)
                        continue
                    chunk = os.read(key.fd, 65536)
                    if not chunk:
                        raise HostError('tool host exited')
                    self._buffer += chunk
                    end = self._buffer.find(b'\n')
                    if (end if end >= 0 else len(self._buffer)) > max_bytes:
                        raise HostError('tool host reply is too large')
                    if end >= 0:
                        if pending or end != len(self._buffer) - 1:
                            raise HostError('tool host broke the protocol')
                        line = bytes(self._buffer[:end])
                        self._buffer.clear()
                        return line

    def _exchange(self, root, tool, arguments, deadline, max_bytes):
        """Send one already-checked request; return dict(ok, text)."""
        if self._dead or self.proc is None:
            raise HostError('tool host is not running')
        self._sequence += 1
        request = json.dumps({'jsonrpc': '2.0', 'id': self._sequence, 'method': 'tools/call',
                              'params': {'name': tool, 'arguments': arguments or {}}})
        try:
            line = self._transfer(f'{root or "-"} {request}\n'.encode(), deadline, max_bytes)
            try:
                reply = json.loads(line.decode('utf-8', errors='replace'))
                result = reply.get('result')
                if result is None:
                    return {'ok': False, 'text': str(reply['error']['message'])}
                text = ''.join(part['text'] for part in result['content'])
                return {'ok': not result.get('isError') or result['isError'] == 'false',
                        'text': text}
            except (ValueError, KeyError, TypeError, AttributeError, RecursionError):
                raise HostError('tool host broke the protocol') from None
        except BaseException:
            self.close()
            raise

    def call(self, tool, args, deadline, max_bytes):
        arguments, root = policy.check(tool, args, self.roots)
        if self._dead or self.proc is None:
            raise HostError('tool host is not running')
        if root is not None:
            if root in self._no_git:
                return {'ok': False, 'text': f'git: root {root}: {self._no_git[root]}'}
            parts = Path(arguments['path']).relative_to(Path('/roots', root)).parts
            if any(os.path.lexists(self.roots[root].joinpath(*parts[:i], '.git'))
                   for i in range(1, len(parts) + 1)):
                return {'ok': False, 'text': 'git: nested repositories are not supported'}
        return self._exchange(root, tool, arguments, deadline, max_bytes)

    def close(self):
        """Kill the host and everything it started.  Safe to call repeatedly."""
        self._dead = True
        process, self.proc = self.proc, None
        init, self._init = self._init, None
        if process is not None:
            try:
                os.killpg(process.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            process.wait()
            for stream in (process.stdin, process.stdout):
                if stream:
                    stream.close()
        if init is not None:
            try:
                signal.pidfd_send_signal(init, signal.SIGKILL)
            except ProcessLookupError:
                pass
            with selectors.DefaultSelector() as selector:
                selector.register(init, selectors.EVENT_READ)
                selector.select(5)
            os.close(init)
