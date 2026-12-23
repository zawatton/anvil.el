"""The worker and tool host get an empty network namespace in every environment."""
import json
import os
from pathlib import Path
import select
import subprocess
import sys
import tempfile
import time
import unittest
from unittest.mock import patch

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / 'code-mode'))
import confine
import server as cm


class LauncherTest(unittest.TestCase):
    def test_denied_netlink_selects_nested(self):
        with patch('confine.socket.socket', side_effect=PermissionError):
            self.assertEqual(confine.launcher(), confine.NESTED)

    def test_allowed_netlink_selects_direct(self):
        with patch('confine.socket.socket'):
            self.assertEqual(confine.launcher(), confine.DIRECT)

    def test_nested_network_is_new_and_empty(self):
        script = 'readlink /proc/self/ns/net; tail -n +3 /proc/net/dev; cat /proc/net/route'
        done = subprocess.run([*confine.NESTED, '--cap-drop', 'ALL', '--ro-bind', '/', '/',
                               '--proc', '/proc', 'sh', '-c', script],
                              capture_output=True, text=True, timeout=20)
        self.assertEqual(done.returncode, 0, done.stderr)
        namespace, *interfaces = done.stdout.splitlines()
        self.assertNotEqual(namespace, os.readlink('/proc/self/ns/net'))
        self.assertEqual([line.split(':')[0].strip() for line in interfaces if ':' in line], ['lo'])

    def test_worker_runs_nested(self):
        with tempfile.TemporaryDirectory() as state, \
                patch('confine.launcher', return_value=confine.NESTED):
            result = cm.Server({'state_root': state, 'inputs': {}}).run('(+ 1 2)')
        self.assertEqual((result['status'], result['output']), ('ok', '3'))

    def test_failed_unshare_never_runs_the_worker(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory).resolve()
            for name, body in (('unshare', 'echo "unshare: failed: secret-detail" >&2; exit 1'),
                               ('bwrap', f': > "{root}/ran"')):
                (root / name).write_text(f'#!/bin/sh\n{body}\n')
                (root / name).chmod(0o700)
            path = f'{root}:{os.environ["PATH"]}'
            with patch.dict('os.environ', PATH=path), patch.object(os, 'defpath', path), \
                    patch('confine.launcher', return_value=confine.NESTED):
                result = cm.Server({'state_root': str(root / 'state'), 'inputs': {}}).run('1')
            self.assertFalse((root / 'ran').exists())
        self.assertEqual(result['status'], 'confinement-unavailable')
        self.assertNotIn('secret-detail', json.dumps(result))


class StopTest(unittest.TestCase):
    def test_nothing_in_the_sandbox_outlives_stop(self):
        # Many members make a stop that does not wait for them visible.
        script = 'for i in $(seq 40); do sleep 60 & done; echo up; wait'
        for prefix in (confine.DIRECT, confine.NESTED):
            for _ in range(5):
                with self.subTest(prefix=prefix[0]), \
                        patch('confine.launcher', return_value=prefix):
                    process, init = confine.spawn(
                        ['--die-with-parent', '--ro-bind', '/', '/', '--proc', '/proc',
                         '--dev', '/dev', 'bash', '-c', script],
                        time.monotonic() + 10, stdout=subprocess.PIPE)
                    self.assertEqual(process.stdout.readline(), b'up\n')
                    watch = os.dup(init)
                    confine.stop(process, init)
                    process.stdout.close()
                    # The pidfd is readable only once the whole pid namespace is gone.
                    gone = select.select([watch], [], [], 0)[0]
                    os.close(watch)
                    self.assertTrue(gone)


if __name__ == '__main__':
    unittest.main()
