#!/usr/bin/env bash
# Usage: lane-launch.sh CONFIG.json [CPU]
# ANVIL_LANE_CPUS lists the permitted CPUs (default 10,12,13,14).
set -euo pipefail
ulimit -v 8388608
repo=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd)
exec 3<&0
exec python3 - "$repo" "$@" <<'PYTHON'
import json, os, sys, time
from pathlib import Path
repo, *args = sys.argv[1:]
if not 1 <= len(args) <= 2:
    raise SystemExit('usage: lane-launch.sh CONFIG.json [CPU]')
config = Path(args[0]).resolve(strict=True)
allowed = set(map(int, os.environ.get('ANVIL_LANE_CPUS', '10,12,13,14').split(',')))
allowed &= os.sched_getaffinity(0)
if len(args) == 2:
    allowed &= {int(args[1])}
if not allowed:
    raise SystemExit('no permitted CPU available')
def sample():
    rows = {}
    for line in Path('/proc/stat').read_text().splitlines():
        key, *values = line.split()
        if key in {'cpu'+str(n) for n in allowed}:
            rows[int(key[3:])] = list(map(int, values[:8]))
    return rows
a = sample(); time.sleep(1); b = sample()
def idle(n):
    d = [y-x for x,y in zip(a[n], b[n])]
    return (d[3]+d[4])/max(1,sum(d))
cpu = max(allowed, key=idle)
state = Path(json.loads(config.read_text())['state_root']).resolve()
state.mkdir(mode=0o700, parents=True, exist_ok=True)
os.environ.update(TMPDIR=str(state), TEMP=str(state), TMP=str(state))
os.sched_setaffinity(0, {cpu})
os.dup2(3, 0); os.close(3)
os.execv(sys.executable, [sys.executable, str(Path(repo)/'code-mode/server.py'),
                        '--server-id', 'anvil-code-mode', '--config', str(config)])
PYTHON
