#!/usr/bin/env python3
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

SCRIPT = Path(__file__).resolve().parents[1] / "bin" / "anvil-ert-one"


class AnvilErtOneTest(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.root = Path(self.temp.name)
        (self.root / "tests").mkdir()
        self.test_file = self.root / "tests" / "fixture.el"
        self.test_file.write_text("(ert-deftest sample-test () (should t))\n")
        self.runtime = self.root / "fake-emacs"
        self.runtime.write_text("""#!/usr/bin/env python3
import os
if os.environ['MODE'] == 'pass':
 print('passed 1/1 sample-test')
 raise SystemExit(0)
print('Test sample-test backtrace:')
for i in range(50): print('  frame-' + str(i))
print('FAILED 1/1 sample-test')
raise SystemExit(1)
""")
        self.runtime.chmod(0o755)

    def tearDown(self):
        self.temp.cleanup()

    def run_one(self, mode):
        env = dict(os.environ, MODE=mode)
        return subprocess.run([sys.executable, str(SCRIPT), str(self.test_file),
                               "sample-test", "--runtime", str(self.runtime)],
                              env=env, text=True, capture_output=True, check=False)

    def test_runtime_selection_and_pass(self):
        result = self.run_one("pass")
        self.assertEqual(result.returncode, 0)
        self.assertIn("passed sample-test", result.stdout)

    def test_failure_traceback_is_capped(self):
        result = self.run_one("fail")
        self.assertEqual(result.returncode, 1)
        self.assertIn("backtrace:", result.stdout)
        self.assertLessEqual(len(result.stdout.splitlines()), 40)


if __name__ == "__main__":
    unittest.main()
