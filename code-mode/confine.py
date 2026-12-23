"""Start bubblewrap without a network and stop everything inside it."""
import json
import os
import selectors
import signal
import socket
import subprocess
import time

DIRECT = ('bwrap', '--unshare-all')
# unshare(1) gives a new network namespace whose only interface, lo, is down.
# --share-net then shares that namespace, never the caller's.
NESTED = ('unshare', '--user', '--map-current-user', '--net', '--',
          'bwrap', '--unshare-all', '--share-net')
SETUP_ERRORS = (b'bwrap:', b'unshare:')


def launcher():
    """Return the command prefix that starts bubblewrap without a network.

    bwrap brings lo up through a netlink socket. An outer sandbox such as
    Codex's may deny that socket while still allowing new namespaces.
    """
    try:
        socket.socket(socket.AF_NETLINK, socket.SOCK_RAW, socket.NETLINK_ROUTE).close()
    except PermissionError:
        return NESTED
    return DIRECT


def spawn(arguments, deadline, pass_fds=(), **options):
    """Start bubblewrap with ARGUMENTS.  Return (process, init pidfd or None)."""
    read_end, write_end = os.pipe()
    try:
        process = subprocess.Popen([*launcher(), '--info-fd', str(write_end), *arguments],
                                   start_new_session=True, env={},
                                   pass_fds=(*pass_fds, write_end), **options)
    except BaseException:
        os.close(read_end)
        raise
    finally:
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
        init = os.pidfd_open(json.loads(info)['child-pid'])
    except (ValueError, KeyError, OSError):
        pass  # bwrap failed during setup; the caller sees end of file
    finally:
        os.close(read_end)
    return process, init


def stop(process, init):
    """Kill the sandbox and wait until no process inside it is left."""
    try:
        os.killpg(process.pid, signal.SIGKILL)
    except ProcessLookupError:
        pass
    process.wait()
    if init is not None:
        try:
            signal.pidfd_send_signal(init, signal.SIGKILL)
        except ProcessLookupError:
            pass
        # The pid namespace's init exits only after all its members have.
        with selectors.DefaultSelector() as selector:
            selector.register(init, selectors.EVENT_READ)
            selector.select(5)
        os.close(init)
