#!/usr/bin/env python3
"""Run every code-mode Python suite, most in parallel; a skipped test is a failure.

Needs Linux with bubblewrap, libseccomp, GNU Emacs, git, and the full history.
"""
from concurrent.futures import ThreadPoolExecutor
import os
from pathlib import Path
import re
import resource
import subprocess
import sys
import time

ROOT = Path(__file__).resolve().parents[1]
PATTERNS = ('test_code_mode_*.py', 'test_doc64_*.py')
MEMORY = 8 * 1024 ** 3
TIMEOUT = 300
# Real tasks under the product's 30-second deadline: do not make them share the machine.
SOLO = 'test_doc64_phase2_e2e.py'


def limit_memory():
    # Soft only: the benchmark runner needs an unlimited hard limit.
    _, hard = resource.getrlimit(resource.RLIMIT_AS)
    soft = MEMORY if hard == resource.RLIM_INFINITY else min(MEMORY, hard)
    resource.setrlimit(resource.RLIMIT_AS, (soft, hard))


def run(path):
    start = time.monotonic()
    try:
        done = subprocess.run([sys.executable, '-m', 'unittest', 'discover', '-s', 'tests', '-p', path.name],
                              cwd=ROOT, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True,
                              timeout=TIMEOUT, preexec_fn=limit_memory)
        code, output = done.returncode, done.stdout
    except subprocess.TimeoutExpired as error:
        code, output = 'timeout', (error.stdout or b'').decode(errors='replace')
    count = re.search(r'^Ran (\d+) tests?', output, re.M)
    tests = int(count[1]) if count else 0
    skipped = re.search(r'^OK \(.*skipped=(\d+)', output, re.M)
    passed = code == 0 and tests > 0 and not skipped
    return path.name, passed, tests, time.monotonic() - start, output


def main():
    (ROOT / '.lane-tmp').mkdir(exist_ok=True)
    cpus = os.sched_getaffinity(0)
    if not {10, 12, 13, 14} <= cpus:
        # The defaults are one owner's lanes. Elsewhere any CPUs will do.
        os.environ.setdefault('ANVIL_LANE_CPUS', ','.join(map(str, sorted(cpus)[:4])))
    paths = sorted(path for pattern in PATTERNS for path in (ROOT / 'tests').glob(pattern))
    os.environ['E2E_VERBOSE'] = '1'
    results = [run(path) for path in paths if path.name == SOLO]
    for *_, output in results:
        print(*re.findall(r"^\w+ \{.*'duration_ms': \d+", output, re.M), sep='\n')
    with ThreadPoolExecutor(min(4, len(os.sched_getaffinity(0)))) as pool:
        results += pool.map(run, [path for path in paths if path.name != SOLO])
    for name, passed, tests, seconds, output in results:
        if not passed:
            print(f'===== {name}\n{output}')
    for name, passed, tests, seconds, _ in results:
        print(f'{"PASS" if passed else "FAIL"} {name}: {tests} tests, {seconds:.1f}s')
    print(f'total: {sum(row[2] for row in results)} tests in {len(results)} files')
    return 0 if results and all(row[1] for row in results) else 1


if __name__ == '__main__':
    sys.exit(main())
