#!/usr/bin/env python3
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

SCRIPT = Path(__file__).resolve().parents[1] / "bin" / "anvil-binary-diff"


class BinaryDiffTest(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.root = Path(self.temp.name)
        self.base = self.root / "base.bin"
        self.tree = self.root / "tree.bin"
        self.base.touch()
        self.tree.touch()
        self.nm = self.root / "nm"
        self.objdump = self.root / "objdump"
        self.nm.write_text("""#!/usr/bin/env python3
import sys
if sys.argv[-1].endswith('base.bin'):
 print('stable T 1000 1\\nchanged T 1010 2\\ngone T 1020 1')
else:
 print('stable T 9000 1\\nchanged T 9010 3\\nadded T 9020 1')
""")
        self.objdump.write_text("""#!/usr/bin/env python3
import sys
if sys.argv[-1].endswith('base.bin'):
 print('00001000 <stable>:\\n 1000: ret\\n00001010 <changed>:\\n 1010: mov $0x1,%eax\\n00001020 <gone>:\\n 1020: ret')
else:
 print('00009000 <stable>:\\n 9000: ret\\n00009010 <changed>:\\n 9010: mov $0x2,%eax\\n00009020 <added>:\\n 9020: ret')
""")
        self.nm.chmod(0o755)
        self.objdump.chmod(0o755)

    def tearDown(self):
        self.temp.cleanup()

    def run_diff(self, *extra):
        return subprocess.run([sys.executable, str(SCRIPT), str(self.base), str(self.tree),
                               "--nm", str(self.nm), "--objdump", str(self.objdump), *extra],
                              text=True, capture_output=True, check=False)

    def test_changed_new_lost_and_normalized_addresses(self):
        result = self.run_diff()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("changed=1 new=1 lost=1", result.stdout)
        self.assertIn("changed: changed", result.stdout)
        self.assertIn("new: added", result.stdout)
        self.assertIn("lost: gone", result.stdout)
        self.assertNotIn("stable", result.stdout)

    def test_output_limit_counts_omitted_functions(self):
        result = self.run_diff("--max-chars", "100")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertLessEqual(len(result.stdout), 100)
        self.assertRegex(result.stdout, r"omitted=[1-9]")


if __name__ == "__main__":
    unittest.main()
