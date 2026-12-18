#!/usr/bin/env python3
"""Replay existing MCP handlers locally; count UTF-8 bytes and o200k tokens.

Run under taskset/ulimit/timeout. Inputs are explicit; raw traffic stays in OUT.
Requires tiktoken (0.14.0 used for the published run). No model/API calls.
"""
import argparse
import hashlib
import json
import os
from pathlib import Path
import subprocess
import time
import tiktoken

p = argparse.ArgumentParser(__doc__)
p.add_argument('--build', type=Path, required=True)
p.add_argument('--logs', type=Path, nargs='+', required=True)
p.add_argument('--out', type=Path, required=True)
p.add_argument('--reuse-trace', action='store_true', help='Recompute projections without replaying unchanged inputs')
p.add_argument('--refresh-task', choices=['a','b','c'], help='With --reuse-trace, replay only the changed task')
a = p.parse_args()
if a.refresh_task and not a.reuse_trace:
    p.error('--refresh-task requires --reuse-trace')
repo = Path(__file__).resolve().parents[2]
out = a.out.resolve()
out.mkdir(parents=True, exist_ok=True)
enc = tiktoken.get_encoding('o200k_base')
def dump(path, x):
    path.write_text(json.dumps(x, ensure_ascii=False, indent=2) + '\n')
def identity(path):
    b = path.read_bytes()
    return dict(name=path.name, bytes=len(b), lines=len(b.splitlines()),
                sha256=hashlib.sha256(b).hexdigest())
if a.reuse_trace:
    previous = json.loads((out/'summary.json').read_text())
    assert previous['source'] == identity(a.build)
    assert previous['logs'] == [identity(x) for x in a.logs]

# A real ~83k-line build definition and all textual references in that file.
source = a.build.resolve()
lines = source.read_text().splitlines(True)
symbol = 'nelisp-standalone--regexp-bytecode-src'
start = next(i for i, s in enumerate(lines) if s.startswith('(defun ' + symbol + ' '))
end = next(i for i in range(start + 1, len(lines)) if lines[i].startswith('(defun '))
refs = [i + 1 for i, s in enumerate(lines) if symbol in s and i != start]
calls = []
def call(task, tool, **args):
    calls.append(dict(task=task, tool=tool, args=args))
call('a', 'emacs-eval', expression='(anvil-file-read-regexp ' + json.dumps(str(source)) + ' ' + json.dumps(symbol) + ' 0)')
for offset in range(start, end, 100):
    call('a', 'file-read', path=str(source), offset=str(offset), limit=str(min(100, end-offset)))
for line in refs:
    call('a', 'file-read', path=str(source), offset=str(max(0, line-3)), limit='6')

# A coordinator can concatenate separate real suite logs; do not repeat padding.
bundle = out / 'gate-bundle.log'
bundle.write_bytes(b''.join(b'\n=== '+x.name.encode()+b' ===\n'+x.read_bytes() for x in a.logs))
for offset in range(0, len(bundle.read_bytes().splitlines()), 200):
    call('b', 'file-read', path=str(bundle), offset=str(offset), limit='200')

# Actual GNU font-lock corpus: capture every regexp invocation, with API path.
# This is not NeLisp native/fallback attribution; see the design's limitation.
corpus = '''(let ((events nil) (case-name nil))
  (dolist (case '((emacs-lisp-mode . "(defun sample (x) (if (stringp x) x nil))\\n")
                  (python-mode . "value: int = 42\\nleft, *rest = items\\n")
                  (sh-mode . "#!/bin/sh\\nfor x in a b; do echo $x; done\\n")))
    (let* ((mode (car case)) (case-name (symbol-name mode)))
      (require (pcase mode ('emacs-lisp-mode 'elisp-mode) ('python-mode 'python) (_ 'sh-script)))
      (cl-letf (((symbol-function 'doc64-record)
                 (lambda (api old pattern &rest args)
                   (push (list case-name api pattern) events)
                   (apply old pattern args))))
        (dolist (api '(string-match string-match-p re-search-forward re-search-backward looking-at))
          (advice-add api :around (apply-partially #'doc64-record api)))
        (unwind-protect
            (with-temp-buffer
              (dotimes (_ 24) (insert (cdr case)))
              (funcall mode) (font-lock-mode 1) (font-lock-ensure))
          (dolist (api '(string-match string-match-p re-search-forward re-search-backward looking-at))
            (advice-remove api (apply-partially #'doc64-record api)))))))
  (nreverse events))'''
# Use an isolated batch process for capture so advice never enters a live daemon.
capture = out / 'corpus.el'
# advice-remove needs the same closure identity, so retain each exact wrapper.
corpus = corpus.replace("(let ((events nil) (case-name nil))", "(let ((events nil) (case-name nil) (wrappers nil))")
corpus = corpus.replace("(advice-add api :around (apply-partially #'doc64-record api))", "(let ((wrapper (apply-partially #'doc64-record api))) (push (cons api wrapper) wrappers) (advice-add api :around wrapper))")
corpus = corpus.replace("(advice-remove api (apply-partially #'doc64-record api))", "(advice-remove api (cdr (assq api wrappers)))")
capture.write_text(";;; -*- lexical-binding: t; -*-\n(require 'cl-lib)\n(require 'json)\n(with-temp-file (getenv \"DOC64_CORPUS\") (insert (json-encode (vconcat (mapcar #'vconcat " + corpus + ")))))\n")
env = dict(os.environ, DOC64_CORPUS=str(out/'corpus.json'))
if not a.reuse_trace:
    with (out/'capture.log').open('w') as log:
        subprocess.run(['emacs','-Q','--batch','-l',str(capture)],env=env,stdout=log,stderr=log,check=True,timeout=60)
events = json.loads((out/'corpus.json').read_text())
for offset in range(0, len(events), 100):
    page = out / f'events-{offset}.json'
    dump(page, events[offset:offset+100])
    call('c', 'file-read', path=str(page), offset='0', limit='1000')

old_trace = json.loads((out/'trace.json').read_text()) if a.reuse_trace else []
dump(out/'spec.json', dict(calls=[c for c in calls if not a.refresh_task or c['task']==a.refresh_task]))
env = dict(os.environ, DOC64_SPEC=str(out/'spec.json'), DOC64_TRACE=str(out/'trace.json'))
t0 = time.monotonic()
if not a.reuse_trace or a.refresh_task:
    with (out/'replay.log').open('w') as log:
        subprocess.run(['emacs','-Q','--batch','-L',str(repo),'-l',str(repo/'benchmarks/doc64/replay.el')],env=env,stdout=log,stderr=log,check=True,timeout=180)
trace = json.loads((out/'trace.json').read_text())
if a.refresh_task:
    trace = [r for r in old_trace if r['task'] != a.refresh_task] + trace
    dump(out/'trace.json', trace)
dump(out/'traffic.json', [dict(task=r['task'], request_bytes=len(r['request'].encode()),
    request_tokens=len(enc.encode(r['request'], disallowed_special=())),
    response_bytes=len(r['response'].encode()),
    response_tokens=len(enc.encode(r['response'], disallowed_special=())),
    request_sha256=hashlib.sha256(r['request'].encode()).hexdigest(),
    response_sha256=hashlib.sha256(r['response'].encode()).hexdigest()) for r in trace])
# Small result projections; not a measurement of a nonexistent code-mode server.
from collections import Counter
import re
verdicts = []
for path in a.logs:
    text = path.read_text(errors='replace')
    terminal = re.findall(r'gate report:.*\(ran (\d+), failed (\d+), skipped (\d+)\)', text)
    if terminal:
        ran, failed, skipped = map(int, terminal[-1])
        verdicts.append(dict(suite=path.name, verdict='FAIL' if failed else 'PASS', ran=ran, failed=failed, skipped=skipped))
    else:
        verdicts.append(dict(suite=path.name, verdict='UNKNOWN', reason='no recognized terminal gate report'))
counts = Counter((e[0], e[1]) for e in events)
results = {'a': dict(symbol=symbol, definition=[start+1,end], textual_reference_lines=refs),
           'b': dict(rows=verdicts),
           'c': dict(events=len(events), unique_patterns=len(set(str(e[2]) for e in events)),
                     paths=[dict(corpus=k[0],api=k[1],calls=v) for k,v in sorted(counts.items())],engine='GNU Emacs')}
programs = {
 'a': '(let* ((d (anvil-api-definition source symbol)) (r (anvil-api-references source symbol))) (list :definition (anvil-api-location d) :references (mapcar #\'anvil-api-location r)))',
 'b': '(anvil-skill-gate-rows log-path :unknown-policy \'unknown :output \'suite-rows)',
 'c': '(anvil-skill-regexp-census corpus-path :group-by \'(corpus api) :include-unique-pattern-count t)'}
summary = dict(method='local real MCP JSON-RPC dispatcher; code mode projected', tokenizer='o200k_base',
               tokenizer_version=tiktoken.__version__, source=identity(source), logs=[identity(x) for x in a.logs],
               bundle=identity(bundle), corpus_events=len(events), rows={}, replay_seconds=sum(r['seconds'] for r in trace), projection_seconds=time.monotonic()-t0)
def volume(s):
    return dict(bytes=len(s.encode()), tokens=len(enc.encode(s, disallowed_special=())))
for task in results:
    rows = [r for r in trace if r['task']==task]
    req = [volume(r['request']) for r in rows]
    resp = [volume(r['response']) for r in rows]
    projected_req = json.dumps(dict(jsonrpc='2.0',id=1,method='tools/call',params=dict(name='anvil-code-run',arguments=dict(program=programs[task],bindings=dict(source='input',symbol=symbol,log_path='input',corpus_path='input')))))
    projected_resp = json.dumps(dict(jsonrpc='2.0',id=1,result=dict(content=[dict(type='text',text=json.dumps(results[task]))])))
    direct = {k:sum(x[k] for x in req+resp) for k in ('bytes','tokens')}
    projected = {k:volume(projected_req)[k]+volume(projected_resp)[k] for k in ('bytes','tokens')}
    summary['rows'][task] = dict(calls=len(rows),request={k:sum(x[k] for x in req) for k in direct}, response={k:sum(x[k] for x in resp) for k in direct}, direct=direct,projected=projected, reduction_percent=round(100*(1-projected['tokens']/direct['tokens']),2),handler_seconds=sum(r['seconds'] for r in rows), result=results[task])
dump(out/'summary.json',summary)
print(json.dumps({k:{x:v[x] for x in ('calls','direct','projected','reduction_percent')} for k,v in summary['rows'].items()}))
