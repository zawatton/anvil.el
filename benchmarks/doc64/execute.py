#!/usr/bin/env python3
"""Actual Phase 1 MCP stdio replay; no model inference or whole gate execution.
Uses frozen Doc64 inputs/trace; raw input/output stays under explicit OUT.
"""
import argparse
from collections import Counter
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess
import time
import tiktoken
p=argparse.ArgumentParser(__doc__)
p.add_argument('--frozen',type=Path,required=True)
p.add_argument('--out',type=Path,required=True)
p.add_argument('--reuse-direct',action='store_true',help='Reuse unchanged direct/optimized controls and p95 from OUT')
p.add_argument('--backend',choices=['emacs','nelisp'],default='emacs')
p.add_argument('--nelisp-binary',type=Path)
p.add_argument('--nelisp-dump',type=Path)
a=p.parse_args(); repo=Path(__file__).resolve().parents[2]
out=a.out.resolve();out.mkdir(parents=True,exist_ok=True)
os.environ['TMPDIR']=str(out);os.environ['TEMP']=str(out);os.environ['TMP']=str(out)
frozen=a.frozen.resolve(); old=json.loads((frozen/'trace.json').read_text())
source=Path(re.findall(r'"([^\"]+)"',next(json.loads(r['request'])['params']['arguments']['expression'] for r in old if r['task']=='a' and 'expression' in json.loads(r['request'])['params']['arguments']))[0])
summary=json.loads((frozen/'summary.json').read_text())
assert hashlib.sha256(source.read_bytes()).hexdigest()==summary['source']['sha256']
inputs={'source':source,'logs':frozen/'gate-bundle.log','events':frozen/'corpus.json'}
state=out/'state';state.mkdir(mode=0o700,exist_ok=True)
config=out/'config.json'; policy=dict(state_root=str(state),inputs={k:dict(path=str(v),export=True) for k,v in inputs.items()},backend=a.backend)
if a.backend=='nelisp':
    policy.update(nelisp_binary=str(a.nelisp_binary.resolve()),nelisp_dump=str(a.nelisp_dump.resolve()))
config.write_text(json.dumps(policy))
# Re-run the frozen direct calls, not projections or old timings.
spec=out/'direct-spec.json';spec.write_text(json.dumps({'calls':[dict(task=r['task'],tool=json.loads(r['request'])['params']['name'],args=json.loads(r['request'])['params']['arguments']) for r in old]}))
env=dict(os.environ,DOC64_SPEC=str(spec),DOC64_TRACE=str(out/'direct.json'))
cached=json.loads((out/'report.json').read_text()) if a.reuse_direct else None
direct=[]
if a.reuse_direct:
    direct=[dict(r,iteration=0) for r in json.loads((out/'direct.json').read_text())]
else:
    for iteration in range(5):
        with (out/f'direct-{iteration}.log').open('w') as log:
            subprocess.run(['emacs','-Q','--batch','-L',str(repo),'-l',str(repo/'benchmarks/doc64/replay.el')],env=env,stdout=log,stderr=log,check=True,timeout=120)
        rows=json.loads((out/'direct.json').read_text())
        direct.extend(dict(r,iteration=iteration) for r in rows)
    (out/'direct-all.json').write_text(json.dumps(direct))
enc=tiktoken.get_encoding('o200k_base')
server=subprocess.Popen(['python3',str(repo/'code-mode/server.py'),'--server-id','anvil-code-mode','--config',str(config)],stdin=subprocess.PIPE,stdout=subprocess.PIPE,text=True)
traffic=[]
def call(method,params,task):
    req=json.dumps(dict(jsonrpc='2.0',id=len(traffic)+1,method=method,params=params),separators=(',',':'))
    start=time.monotonic();server.stdin.write(req+'\n');server.stdin.flush(); resp=server.stdout.readline().strip()
    traffic.append(dict(task=task,request=req,response=resp,seconds=time.monotonic()-start))
    parsed=json.loads(resp);assert 'error' not in parsed,parsed
    return parsed['result']
bootstrap=[]
call('initialize',{},'discovery');call('tools/list',{},'discovery')
# BRIEF-SNIPPET supplies installed signatures; no source fetch is required.
# Discovery is still charged independently to every task.
programs={
'a':'(anvil-api-definition-callers :handle "source" :symbol "nelisp-standalone--regexp-bytecode-src")',
'b':'(anvil-api-gate-summary :handle "logs")',
'c':'(anvil-api-regexp-census :handle "events")'}
env_opt=dict(os.environ,DOC64_INPUTS=json.dumps({k:str(v) for k,v in inputs.items()}),
             DOC64_PROGRAMS=json.dumps(programs),DOC64_OPTIMIZED=str(out/'optimized.json'))
with (out/'optimized.log').open('a') as log:
    if not a.reuse_direct: subprocess.run(['emacs','-Q','--batch','-L',str(repo),'-l',str(repo/'benchmarks/doc64/optimized.el')],env=env_opt,stdout=log,stderr=log,check=True,timeout=60)
optimized=json.loads((out/'optimized.json').read_text())
results={};timings={};workspaces={}
for task,program in programs.items():
    timings[task]=[]
    for i in range(5):
        result=call('tools/call',dict(name='anvil-code-run',arguments=dict(program=program)),task+'-cold')
        e=json.loads(result['content'][0]['text']);assert e['status']=='ok',e
        results[task]=e['output'];workspaces[task]=e['workspace']
        timings[task].append(e['duration_ms']/1000)
    for i in range(5):
        result=call('tools/call',dict(name='anvil-code-run',arguments=dict(program=program,workspace=workspaces[task])),task+'-warm')
        e=json.loads(result['content'][0]['text']);assert e['status']=='ok',e
        timings[task].append(e['duration_ms']/1000)
server.terminate();server.wait()
# Separate oracle parser for b: split suite blocks, last terminal summary.
rows=[]
parts=re.split(r'^=== (.*?) ===\s*$',inputs['logs'].read_text(),flags=re.M)
for name,body in zip(parts[1::2],parts[2::2]):
    terminals=re.findall(r'gate report:.*\(ran (\d+), failed (\d+), skipped (\d+)\)',body)
    counts=list(map(int,terminals[-1])) if terminals else []
    rows.append([name,('FAIL' if counts[1] else 'PASS') if counts else 'UNKNOWN',counts])
# Worker results are Lisp; validate with independent reader, never eval outputs.
checks=out/'oracle.el'
events=json.loads(inputs['events'].read_text()); census=Counter(tuple(e+["unknown"] if len(e)==3 else e) for e in events)
checks.write_text('''(require 'json)
(let ((read-eval nil))
  (let* ((a (read (getenv "RESULT_A"))) (b (read (getenv "RESULT_B"))) (c (read (getenv "RESULT_C")))
         (json-array-type 'list) (oracle (json-read-file (getenv "ORACLE_B"))))
    (unless (equal (mapcar (lambda (r) (list (alist-get 'suite r) (alist-get 'verdict r) (append (alist-get 'counts r) nil))) (append b nil)) oracle) (error "gate oracle mismatch"))
    (unless (= (alist-get 'events c) '''+str(len(events))+''') (error "census mismatch"))
    (unless (> (length (alist-get 'definitions a)) 0) (error "missing definition"))
    (with-temp-file (getenv "NORMALIZED")
      (insert (json-encode `((a . ,a) (c . ,c)))))
    (princ "oracle-b-pass; census-total-pass")))''')
(out/'oracle-b.json').write_text(json.dumps(rows))
env=dict(os.environ,RESULT_A=results['a'],RESULT_B=results['b'],RESULT_C=results['c'],ORACLE_B=str(out/'oracle-b.json'),NORMALIZED=str(out/'normalized.json'))
with (out/'oracle.log').open('w') as log:
    oracle=subprocess.run(['emacs','-Q','--batch','-l',str(checks)],env=env,stdout=log,stderr=log,timeout=30)
assert oracle.returncode==0
normalized=json.loads((out/'normalized.json').read_text())
c=normalized['c']
artifact=state/workspaces['c']/'files'/(c['census_sha256']+'.json')
assert hashlib.sha256(artifact.read_bytes()).hexdigest()==c['census_sha256']
actual=Counter({tuple(row[:4]):row[4] for row in json.loads(artifact.read_text())})
assert actual==census
# Independent lexical oracle for this frozen source: skip comments/strings and
# compare matching parentheses, rather than the worker's read/syntax-ppss path.
text=source.read_text(); stack=[]; forms=[]; i=0
while i<len(text):
    ch=text[i]
    if ch==';':
        end=text.find('\n',i); i=len(text) if end<0 else end; continue
    if ch=='"':
        i+=1
        while i<len(text):
            if text[i]=='\\': i+=2; continue
            if text[i]=='"': i+=1;break
            i+=1
        continue
    if ch=='?':
        i+=1
        if i<len(text) and text[i]=='\\': i+=1
        i+=1;continue
    if ch=='(': stack.append(i)
    elif ch==')' and stack: forms.append((stack.pop(),i))
    i+=1
symbol='nelisp-standalone--regexp-bytecode-src'
def loc(pos):return [text.count('\n',0,pos)+1,pos-(text.rfind('\n',0,pos)+1)]
defs=[[loc(l)[0],loc(r)[0]] for l,r in forms if re.compile(r'\(defun\s+'+re.escape(symbol)+r'\s').match(text,l)]
calls=[loc(l+1) for l,r in forms if re.compile(r'\('+re.escape(symbol)+r'[\s)]').match(text,l)]
assert normalized['a']['definitions']==defs,(normalized['a'],defs)
assert normalized['a']['callers']==calls,(normalized['a'],calls)
def tokens(r):return sum(len(enc.encode(r[k],disallowed_special=())) for k in ('request','response'))
def p95(xs):return sorted(xs)[-1]
brief_tokens=len(enc.encode((repo/'code-mode/BRIEF-SNIPPET.md').read_text(),disallowed_special=()))
report={'brief_tokens':brief_tokens,'backend':a.backend,'cold_components':{'initialize':tokens(traffic[0]),'tools_list':tokens(traffic[1]),**{tag:tokens(next(r for r in traffic if r['task']==tag+'-cold')) for tag in 'abc'}},'method':'actual MCP stdio code-run and fresh direct dispatcher replay','tokenizer':'o200k_base','rows':{},'oracle_exit':oracle.returncode,'oracle_a':'exact spans and callers matched independent lexical scanner','oracle_b':'all suite names/verdicts/counts matched independent parser','oracle_c':'all retained per-pattern/input/API/route rows and hash matched trace oracle','route_coverage':'GNU frozen traces only; NeLisp runtime native/fallback not measured','optimized_control':'warm preinstalled same helpers through one emacs-eval; no confinement; lower-bound tokens',
        'model_latency':'not measured','native_host_control':'unavailable: no native-host execution session exposed; open',
        'engine_route':'frozen GNU events lack NeLisp route labels: open'}
for task,name in zip('abc',('definition-callers','gate-summary','regexp-census')):
    base=sum(tokens(r) for r in direct if r['task']==task and r['iteration']==0)
    warm=next(tokens(r) for r in traffic if r['task']==task+'-warm')
    cold=next(tokens(r) for r in traffic if r['task']==task+'-cold')+sum(tokens(r) for r in traffic if r['task'] in ('discovery','acquire-'+name))
    wire_cold=cold
    cold+=brief_tokens
    d=cached['rows'][task]['direct_p95'] if cached else p95([sum(r['seconds'] for r in direct if r['task']==task and r['iteration']==i) for i in range(5)])
    opt=next(tokens(r) for r in optimized if r['task']==task)
    report['rows'][task]=dict(direct_tokens=base,warm_tokens=warm,cold_tokens=cold,cold_wire_tokens=wire_cold,warm_reduction=100*(1-warm/base),cold_reduction=100*(1-cold/base),cold_p95=p95(timings[task][:5]),warm_p95=p95(timings[task][5:]),direct_p95=d,optimized_direct_tokens=opt,optimized_direct_p95=p95([r["seconds"] for r in optimized if r["task"]==task]),latency_pass=p95(timings[task][5:])<=(d+.1 if task=="a" else d*1.2))
for name,value in [('traffic.json',traffic),('report.json',report),('results.json',results)]: (out/name).write_text(json.dumps(value,ensure_ascii=False,indent=2))
print(json.dumps(report,ensure_ascii=False))
