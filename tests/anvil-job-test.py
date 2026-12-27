#!/usr/bin/env python3
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import time
import unittest

SCRIPT = Path(__file__).resolve().parents[1] / "bin" / "anvil-job"


def wait_done(path, timeout=8):
    until = time.monotonic() + timeout
    while time.monotonic() < until:
        if path.exists():
            value = json.loads(path.read_text())
            if value.get("state") in ("completed", "failed"):
                return value
        time.sleep(0.05)
    raise AssertionError(f"job did not finish: {path}")


class AnvilJobTest(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.root = Path(self.temp.name)
        self.source = self.root / "source"
        self.source.mkdir()
        self.queue = self.root / "queue"
        self.notify = self.root / "done.json"
        (self.source / "value.txt").write_text("snapshot-value\n")

    def tearDown(self):
        self.temp.cleanup()

    def submit(self, notify, memory, command):
        env = dict(os.environ, ANVIL_JOB_AVAILABLE_MB="100")
        return subprocess.run([str(SCRIPT), "--source", str(self.source),
                               "--queue-dir", str(self.queue), "--notify", str(notify),
                               "--memory-mb", str(memory), "--reserve-mb", "0", "--", *command],
                              env=env, text=True, capture_output=True, check=False)

    def test_command_reads_submission_snapshot(self):
        result = self.submit(self.notify, 10,
                             [sys.executable, "-c", "import time; time.sleep(.3); print(open('value.txt').read().strip())"])
        self.assertEqual(result.returncode, 0, result.stderr)
        (self.source / "value.txt").write_text("changed-after-submit\n")
        job = wait_done(self.notify)
        self.assertEqual(job["state"], "completed")
        self.assertIn("snapshot-value", Path(job["log"]).read_text())

    def test_queue_waits_until_memory_budget_is_available(self):
        first_note = self.root / "first.json"
        second_note = self.root / "second.json"
        self.assertEqual(self.submit(first_note, 60,
                         [sys.executable, "-c", "import time; time.sleep(1.2)"]).returncode, 0)
        first_running = time.monotonic() + 3
        while time.monotonic() < first_running:
            if first_note.exists() and json.loads(first_note.read_text()).get("state") == "running":
                break
            time.sleep(.05)
        else:
            self.fail("first job did not start")
        self.assertEqual(self.submit(second_note, 60,
                         [sys.executable, "-c", "print('second')"]).returncode, 0)
        queued = json.loads(second_note.read_text())
        self.assertEqual(queued["state"], "queued")
        self.assertEqual(wait_done(first_note)["state"], "completed")
        self.assertEqual(wait_done(second_note)["state"], "completed")


if __name__ == "__main__":
    unittest.main()
