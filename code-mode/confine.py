"""Choose how bubblewrap gets its empty network namespace."""
import socket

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
