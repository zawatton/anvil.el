"""Channel between the hostile program worker and the confined tool host.

The worker writes `\\x1eanvil-call LENGTH JSON\\n' frames on stdout and reads
one JSON reply line per call from stdin.  Nothing from the worker is trusted.
"""
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import time

import policy
import tool_host

MARKER = b'\x1eanvil-call '
MAX_FRAME = 32768
LIMITS = {'calls': 200, 'reply_bytes': 2 << 20, 'total_bytes': 16 << 20}


class Fatal(Exception):
    """A failure that ends the run; STATUS goes into the envelope."""

    def __init__(self, status):
        super().__init__(status)
        self.status = status


def exported_roots(config, state_root):
    """Return {name: real path} for the roots the owner marked for export."""
    out = {}
    for name, grant in config.get('roots', {}).items():
        if grant.get('export') is not True:
            continue
        path = grant.get('path')
        if not re.fullmatch(r'[A-Za-z0-9_-]{1,64}', name) or not os.path.isabs(str(path)):
            raise ValueError('invalid root')
        real = Path(os.path.realpath(path))
        if not real.is_dir() or real == state_root or real in state_root.parents or state_root in real.parents:
            raise ValueError('root must be a directory apart from state_root')
        out[name] = str(real)
    return out


def budgets(config):
    """Return the per-run budgets; the owner may only lower them."""
    configured = config.get('budgets', {})
    if not set(configured) <= set(LIMITS) or any(type(v) is not int or v < 1 for v in configured.values()):
        raise ValueError('invalid budgets')
    return {name: min(value, configured.get(name, value)) for name, value in LIMITS.items()}


class Broker:
    """Serve the nested calls of one run."""

    def __init__(self, roots, limits, scratch, journal, deadline):
        self.roots, self.limits = roots, limits
        self.scratch, self.journal, self.deadline = scratch, journal, deadline
        self.host = None
        self.buffer = bytearray()
        self.output = bytearray()  # replies not yet written to the worker
        self.calls = self.failed = self.total = 0
        self.errors = {}

    def feed(self, data):
        """Serve every complete frame in DATA; return the count of other bytes."""
        self.buffer += data
        plain = 0
        while True:
            start = self.buffer.find(MARKER)
            if start < 0:
                keep = next((n for n in range(len(MARKER) - 1, 0, -1)
                             if self.buffer.endswith(MARKER[:n])), 0)
                plain += len(self.buffer) - keep
                del self.buffer[:len(self.buffer) - keep]
                return plain
            plain += start
            del self.buffer[:start]
            body = self._body()
            if body is None:
                return plain
            self._serve(body)

    def finish(self):
        """The worker is gone: refuse a cut-off frame, return leftover bytes."""
        if self.buffer.startswith(MARKER):
            self._violation(bytes(self.buffer))
        left = len(self.buffer)
        self.buffer.clear()
        return left

    def flush(self, fd):
        try:
            del self.output[:os.write(fd, self.output)]
        except BlockingIOError:
            pass
        except BrokenPipeError:
            self.output.clear()

    def _body(self):
        head = bytes(self.buffer[len(MARKER):len(MARKER) + 8])
        digits, space, _ = head.partition(b' ')
        if not space:
            if len(head) >= 8 or (head and not head.isdigit()):
                self._violation(head)
            return None
        if not re.fullmatch(rb'[0-9]{1,6}', digits) or int(digits) > MAX_FRAME:
            self._violation(head)
        begin = len(MARKER) + len(digits) + 1
        end = begin + int(digits)
        if len(self.buffer) <= end:
            return None
        if self.buffer[end] != ord('\n'):
            self._violation(head)
        body = bytes(self.buffer[begin:end])
        del self.buffer[:end + 1]
        return body

    def _violation(self, raw):
        self._record(None, raw, 0, time.monotonic(), 'nested-violation')
        raise Fatal('nested-violation')

    def _record(self, tool, raw, reply_bytes, started, outcome):
        line = dict(tool=tool, args_sha256=hashlib.sha256(raw).hexdigest(), args_bytes=len(raw),
                    reply_bytes=reply_bytes, ms=round((time.monotonic() - started) * 1000),
                    outcome=outcome)
        with self.journal.open('a') as journal:
            journal.write(json.dumps(line) + '\n')

    def _call(self, tool, args):
        # Refuse before paying for a host.
        if not self.roots:
            raise policy.Denied('unknown or unexported root')
        policy.check(tool, args, self.roots)
        if self.host is None:
            self.scratch.mkdir(mode=0o700)
            self.host = tool_host.ToolHost(self.roots, self.scratch)
            self.host.start(self.deadline)
        room = min(self.limits['reply_bytes'], self.limits['total_bytes'] - self.total)
        return self.host.call(tool, args, self.deadline, room)

    def _serve(self, body):
        try:
            request = json.loads(body.decode())
            raw = json.dumps(request['args'] if isinstance(request, dict) and 'args' in request else None,
                             sort_keys=True).encode()
        except (ValueError, RecursionError):
            self._violation(body)
        if (not isinstance(request, dict) or set(request) != {'seq', 'tool', 'args'}
                or type(request['seq']) is not int or not isinstance(request['tool'], str)
                or not isinstance(request['args'], dict)):
            self._violation(body)
        seq, tool, args = request['seq'], request['tool'], request['args']
        if seq != self.calls + 1:
            self._violation(body)
        # Only names from the table are ever repeated anywhere.
        name = tool if tool in policy.TOOLS else 'unknown'
        started = time.monotonic()
        if self.calls >= self.limits['calls']:
            self._record(name, raw, 0, started, 'nested-budget')
            raise Fatal('nested-budget')
        self.calls += 1
        try:
            result = self._call(tool, args)
            ok, text = result['ok'], result['text']
            outcome, reason = ('ok', None) if ok else ('error', 'tool reported an error')
        except policy.Denied as error:
            ok, text, outcome, reason = False, str(error), 'denied', str(error)
        except tool_host.HostError as error:
            status = ('timeout' if time.monotonic() >= self.deadline else
                      'nested-budget' if str(error) == 'tool host reply is too large' else 'nested-host')
            self.failed += 1
            self._record(name, raw, 0, started, status)
            raise Fatal(status) from None
        except (OSError, ValueError, RecursionError):
            ok, text, outcome, reason = False, 'invalid argument', 'denied', 'invalid argument'
        if not ok:
            self.failed += 1
            self.errors[seq] = {'tool': name, 'reason': reason}
        reply = json.dumps({'seq': seq, 'ok': ok, 'text': text},
                           ensure_ascii=False).encode(errors='replace') + b'\n'
        self.total += len(reply)
        self.output += reply
        self._record(name, raw, len(reply), started, outcome)

    def close(self):
        """Kill the tool host, if one started, and remove its scratch."""
        try:
            if self.host is not None:
                self.host.close()
        finally:
            shutil.rmtree(self.scratch, ignore_errors=True)
