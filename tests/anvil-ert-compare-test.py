#!/usr/bin/env python3
import os
from pathlib import Path
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parents[1]
SCRIPT = ROOT / "bin" / "anvil-ert-compare"


def main():
    with tempfile.TemporaryDirectory() as temporary:
        base = Path(temporary) / "base"
        tree = Path(temporary) / "tree"
        for root in (base, tree):
            (root / "tests").mkdir(parents=True)
        common = "(require 'ert)\n(ert-deftest same-test () (should t))\n"
        (base / "tests" / "case.el").write_text(common + "(ert-deftest changed-test () (should t))\n")
        (tree / "tests" / "case.el").write_text(common + "(ert-deftest changed-test () (should nil))\n")
        result = subprocess.run([str(SCRIPT), str(base), str(tree), "tests/case.el"],
                                text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                                timeout=20, check=False)
        assert result.returncode == 0, result.stderr
        assert "changed-test: base=passed, tree=failed" in result.stdout, result.stdout
        assert "first difference:" in result.stdout, result.stdout
        assert "same-test" not in result.stdout, result.stdout
        assert len(result.stdout) < 2000
        many = "(require 'ert)\n" + "".join(
            f"(ert-deftest diff-{index:02d} () (should nil))\n" for index in range(15))
        (tree / "tests" / "many.el").write_text(many)
        passed = "(require 'ert)\n" + "".join(
            f"(ert-deftest diff-{index:02d} () (should t))\n" for index in range(15))
        (base / "tests" / "many.el").write_text(passed)
        bounded = subprocess.run([str(SCRIPT), str(base), str(tree), "tests/many.el", "--limit", "2"],
                                 text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                                 timeout=20, check=False)
        assert bounded.returncode == 0, bounded.stderr
        assert "13 differing test(s) omitted" in bounded.stdout, bounded.stdout
        assert len(bounded.stdout) < 2000
    print("ok: differing ERT states, first condition, and omission count")


if __name__ == "__main__":
    main()
