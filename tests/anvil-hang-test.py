#!/usr/bin/env python3
import os
from pathlib import Path
import subprocess
import sys
import tempfile

ROOT = Path(__file__).resolve().parents[1]
SCRIPT = ROOT / "bin" / "anvil-hang"


def main():
    with tempfile.TemporaryDirectory() as temporary:
        proc = Path(temporary) / "proc"
        task = proc / "4242" / "task" / "4242"
        task.mkdir(parents=True)
        (proc / "4242" / "status").write_text("Name:\tworker\nState:\tR (running)\n")
        (task / "stack").write_text("[<01>] worker_loop+0x10/0x20\n[<02>] wait_event+0x1/0x2\n")
        (task / "wchan").write_text("worker_loop\n")
        environment = dict(os.environ, ANVIL_PROC_ROOT=str(proc))
        result = subprocess.run([str(SCRIPT), "4242", "--method", "proc", "--interval", "0.01"],
                                env=environment, text=True, stdout=subprocess.PIPE,
                                stderr=subprocess.PIPE, timeout=5, check=False)
        assert result.returncode == 0, result.stderr
        assert "samples=3" in result.stdout, result.stdout
        assert result.stdout.count("sample ") == 3, result.stdout
        assert "worker_loop" in result.stdout and "wait_event" in result.stdout, result.stdout
        assert "common top frames:" in result.stdout, result.stdout
        fake_bin = Path(temporary) / "bin"
        fake_bin.mkdir()
        fake_gdb = fake_bin / "gdb"
        fake_gdb.write_text("#!/bin/sh\nprintf '#0  0x01 in worker_loop ()\\n#1  0x02 in wait_event ()\\n'\n")
        fake_gdb.chmod(0o755)
        gdb_env = dict(environment, PATH=str(fake_bin) + os.pathsep + os.environ.get("PATH", ""))
        gdb_result = subprocess.run([str(SCRIPT), "4242", "--method", "gdb", "--interval", "0.01"],
                                    env=gdb_env, text=True, stdout=subprocess.PIPE,
                                    stderr=subprocess.PIPE, timeout=5, check=False)
        assert gdb_result.returncode == 0, gdb_result.stderr
        assert "source=gdb" in gdb_result.stdout and "worker_loop" in gdb_result.stdout, gdb_result.stdout
        missing_gdb_path = Path(temporary) / "missing-gdb-bin"
        missing_gdb_path.mkdir()
        missing_gdb_env = dict(environment, PATH=str(missing_gdb_path))
        missing_gdb = subprocess.run(
            [sys.executable, str(SCRIPT), "4242", "--method", "gdb", "--interval", "0.01"],
            env=missing_gdb_env, text=True, stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, timeout=5, check=False)
        assert missing_gdb.returncode == 2, (missing_gdb.returncode, missing_gdb.stdout, missing_gdb.stderr)
        assert "gdb is not installed" in missing_gdb.stderr, missing_gdb.stderr
    print("ok: gdb and proc sampling plus common symbols")


if __name__ == "__main__":
    main()
