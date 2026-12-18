#!/usr/bin/env python3
"""Run one long command to completion and print one compact JSON result.

The full output goes to a log file.  The caller blocks, so an agent needs one
model turn for a build or gate instead of one per progress check.
"""
import argparse
import collections
import json
import os
from pathlib import Path
import re
import resource
import signal
import subprocess
import sys
import time

LINE = 300                      # longest line kept in the reply
DEFAULT_SHOW = r'\b(FAIL(ED|URE)?|ERROR|[Ee]rror:|Traceback|PASS|verdict)\b'


def clip(line):
    line = line.rstrip('\r\n')
    return line if len(line) <= LINE else line[:LINE - 1] + '…'


def summarize(log, pattern, tail, matches):
    """Return the last matching lines and the tail without loading LOG."""
    found, last, hits, lines = (collections.deque(maxlen=matches),
                                collections.deque(maxlen=tail), 0, 0)
    with log.open(encoding='utf-8', errors='replace') as stream:
        while True:
            line = stream.readline(65536)
            if not line:
                break
            lines += 1
            last.append(clip(line))
            if pattern.search(line):
                hits += 1
                found.append(f'{lines}: {clip(line)}')
    return {'lines': lines, 'matched': hits, 'matches': list(found), 'tail': list(last)}


def stop(proc):
    for sig, grace in ((signal.SIGTERM, 10), (signal.SIGKILL, 10)):
        try:
            os.killpg(proc.pid, sig)
        except ProcessLookupError:
            break
        try:
            proc.wait(grace)
        except subprocess.TimeoutExpired:
            continue
        if sig == signal.SIGKILL:
            break


def run(args):
    pattern = re.compile(args.show or DEFAULT_SHOW)
    log = Path(args.log).absolute()
    log.parent.mkdir(parents=True, exist_ok=True)

    def limits():
        if args.address_kib:
            soft, hard = resource.getrlimit(resource.RLIMIT_AS)
            want = args.address_kib * 1024
            # Only ever lower an inherited cap.
            want = min([want] + [x for x in (soft, hard) if x != resource.RLIM_INFINITY])
            resource.setrlimit(resource.RLIMIT_AS, (want, want))

    start = time.monotonic()
    state = 'finished'
    with log.open('wb') as out:
        try:
            proc = subprocess.Popen(args.command, stdin=subprocess.DEVNULL, stdout=out,
                                    stderr=subprocess.STDOUT, start_new_session=True,
                                    preexec_fn=limits)
        except OSError as error:
            return {'complete': True, 'state': 'not-started', 'exit': 127,
                    'error': f'{type(error).__name__}: {error.strerror}', 'log': str(log)}, 127

        def interrupted(signum, _frame):
            raise KeyboardInterrupt(signum)
        previous = {s: signal.signal(s, interrupted) for s in (signal.SIGTERM, signal.SIGHUP)}
        try:
            size, changed = 0, start
            while True:
                try:
                    proc.wait(1)
                    break
                except subprocess.TimeoutExpired:
                    pass
                now, current = time.monotonic(), os.fstat(out.fileno()).st_size
                if current != size:
                    size, changed = current, now
                if args.timeout and now - start > args.timeout:
                    state = 'timeout'
                elif args.stall and now - changed > args.stall:
                    state = 'stalled'
                if state != 'finished':
                    stop(proc)
                    break
        except KeyboardInterrupt:
            state = 'interrupted'
            stop(proc)
        finally:
            for s, handler in previous.items():
                signal.signal(s, handler)
    code = proc.returncode if state == 'finished' else 124
    result = {'complete': True, 'state': state, 'exit': code,
              'seconds': round(time.monotonic() - start), 'log': str(log)}
    result.update(summarize(log, pattern, args.tail, args.matches))
    return result, (code if code >= 0 else 128 - code)


def main(argv=None):
    parser = argparse.ArgumentParser(prog='anvil-job', description=__doc__)
    parser.add_argument('--log', required=True, help='file that receives the full output')
    parser.add_argument('--show', metavar='REGEX', help='lines worth returning')
    parser.add_argument('--matches', type=int, default=20, help='most recent matches returned')
    parser.add_argument('--tail', type=int, default=3, help='final lines returned')
    parser.add_argument('--timeout', type=float, default=7200, help='seconds; 0 disables')
    parser.add_argument('--stall', type=float, default=0,
                        help='stop after this many seconds without output; 0 disables')
    parser.add_argument('--address-kib', type=int, default=8388608,
                        help='address-space cap; 0 keeps the inherited one')
    parser.add_argument('command', nargs=argparse.REMAINDER)
    args = parser.parse_args(argv)
    if args.command[:1] == ['--']:
        args.command = args.command[1:]
    if not args.command:
        parser.error('a command is required after --')
    if args.matches < 1 or args.tail < 1:
        parser.error('--matches and --tail must be at least 1')
    result, code = run(args)
    print(json.dumps(result, ensure_ascii=False, separators=(',', ':')))
    return code


if __name__ == '__main__':
    sys.exit(main())
