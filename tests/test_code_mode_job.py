"""Contract tests for the blocking job runner."""
import json
import os
from pathlib import Path
import signal
import subprocess
import sys
import tempfile
import time
import unittest

JOB = Path(__file__).resolve().parents[1] / 'code-mode/job.py'


class JobTest(unittest.TestCase):
    def setUp(self):
        self.dir = tempfile.TemporaryDirectory()
        self.addCleanup(self.dir.cleanup)
        self.log = Path(self.dir.name) / 'sub/job.log'

    def job(self, script, *options):
        done = subprocess.run([sys.executable, str(JOB), '--log', str(self.log), *options,
                               '--', 'bash', '-c', script], capture_output=True, text=True)
        return done.returncode, json.loads(done.stdout)

    def test_success_is_compact_and_log_is_complete(self):
        code, r = self.job('seq 1 50000; echo "gate PASS"')
        self.assertEqual((code, r['exit'], r['state'], r['lines']), (0, 0, 'finished', 50001))
        self.assertEqual(r['matches'], ['50001: gate PASS'])
        self.assertEqual(len(r['tail']), 3)
        self.assertEqual(len(self.log.read_text().splitlines()), 50001)

    def test_failure_status_is_preserved(self):
        code, r = self.job('echo "FAIL ir: aca" >&2; exit 7')
        self.assertEqual((code, r['exit'], r['matched']), (7, 7, 1))

    def test_omitted_matches_are_counted(self):
        _, r = self.job('for i in $(seq 30); do echo "FAIL $i"; done', '--matches', '5')
        self.assertEqual((r['matched'], len(r['matches']), r['matches'][-1]), (30, 5, '30: FAIL 30'))

    def test_signal_is_a_failure(self):
        code, r = self.job('kill -9 $$')
        self.assertEqual((code, r['exit']), (137, -9))

    def test_timeout_and_stall_stop_the_whole_group(self):
        for option, state in (('--timeout', 'timeout'), ('--stall', 'stalled')):
            marker = Path(self.dir.name) / state
            code, r = self.job(f'(sleep 4; touch {marker}) & sleep 30', option, '1')
            self.assertEqual((code, r['state']), (124, state))
            time.sleep(3)
            self.assertFalse(marker.exists())

    def test_terminating_the_runner_stops_the_job(self):
        marker = Path(self.dir.name) / 'late'
        proc = subprocess.Popen([sys.executable, str(JOB), '--log', str(self.log), '--', 'bash',
                                 '-c', f'sleep 3; touch {marker}'], stdout=subprocess.PIPE, text=True)
        time.sleep(1)
        proc.send_signal(signal.SIGTERM)
        r = json.loads(proc.communicate(timeout=20)[0])
        self.assertEqual(r['state'], 'interrupted')
        time.sleep(3)
        self.assertFalse(marker.exists())

    def test_address_cap_only_lowers(self):
        _, r = self.job('ulimit -v', '--address-kib', '1000000')
        self.assertEqual(r['tail'], ['1000000'])

    def test_missing_command_and_long_lines(self):
        done = subprocess.run([sys.executable, str(JOB), '--log', str(self.log), '--',
                               '/no/such/command'], capture_output=True, text=True)
        self.assertEqual((done.returncode, json.loads(done.stdout)['state']), (127, 'not-started'))
        _, r = self.job("head -c 5000000 /dev/zero | tr '\\0' x")
        self.assertLessEqual(len(r['tail'][-1]), 300)


if __name__ == '__main__':
    unittest.main()
