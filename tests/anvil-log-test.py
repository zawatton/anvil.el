#!/usr/bin/env python3
from pathlib import Path
import subprocess
import tempfile
import time

ROOT = Path(__file__).resolve().parents[1]
SCRIPT = ROOT / "bin" / "anvil-log"


def main():
    with tempfile.TemporaryDirectory() as tmp:
        log = Path(tmp) / "build.log"
        log.write_text("one\ntwo\nthree\nFAIL: broken\nfive\nsix\nseven\n")
        out = subprocess.check_output([str(SCRIPT), str(log), "--kind", "build"], text=True)
        assert "FAIL: broken" in out
        for line in ("2: two", "3: three", "5: five", "6: six"):
            assert line in out, out
        assert "1: one" not in out and "7: seven" not in out
        error_kind = subprocess.check_output([str(SCRIPT), str(log), "--kind", "test"], text=True)
        assert out == error_kind
        old = time.time() - 120
        log.touch()
        import os
        os.utime(log, (old, old))
        stale = subprocess.check_output([str(SCRIPT), str(log)], text=True)
        assert "running" not in stale.lower(), stale
        assert "quiet" in stale
    print("ok: context is kind-independent and stale logs are quiet")


if __name__ == "__main__":
    main()
