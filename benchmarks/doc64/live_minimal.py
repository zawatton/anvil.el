#!/usr/bin/env python3
"""Live three-arm trial. All logs/state stay in --out; no client config writes."""
import argparse
import json
import os
from pathlib import Path
import resource
import shutil
import subprocess
import time

p=argparse.ArgumentParser()
p.add_argument('--out',type=Path,required=True)
p.add_argument('--codex',required=True)
p.add_argument('--cpu',type=int,choices=[10,12,13,14],required=True)
p.add_argument('--task',choices=['a','b','c'])
p.add_argument('--arm',choices=['shell','mcp','shell-skill'])
p.add_argument('--repeats',type=int,default=None,help='Fixed repeats; disables adaptive repetition')
p.add_argument('--input-dir',type=Path,help='Copy selected task inputs and create a lane-local MCP config')
a=p.parse_args()
if a.repeats is not None and a.repeats < 1: p.error('--repeats must be positive')
# The Python helper is capped; Codex itself must have no virtual-memory limit.
if resource.getrlimit(resource.RLIMIT_AS)[1] != resource.RLIM_INFINITY:
    p.error('Run Python with ulimit -Sv 8388608 and an unlimited hard limit; Codex needs unlimited AS')
resource.setrlimit(resource.RLIMIT_AS,(8388608*1024,resource.RLIM_INFINITY))
repo=Path(__file__).resolve().parents[2]; out=a.out.resolve()
out.mkdir(parents=True,exist_ok=True)
os.sched_setaffinity(0,{a.cpu})
os.environ.update(TMPDIR=str(out),TEMP=str(out),TMP=str(out))
os.environ['PATH']=str(Path(a.codex).parent)+':'+os.environ['PATH']
questions={
'a': 'Find the exact definition line span and every syntactic caller (line and column, zero based column) of nelisp-standalone--regexp-bytecode-src. Report textual candidates separately and state whether dynamic calls are known.',
'b': 'Report every suite as a compact table with exact PASS/FAIL/skipped counts, terminal verdict, and all failing row names. For suites without a terminal gate report, keep gate counts unknown and separately report agreed, parity-failures, standalone-failures, disagreement row count and distinct disagreement names.',
'c': 'Report total regexp events, globally unique patterns, and all counts and unique pattern counts grouped by corpus, API and route. State whether route information is complete; missing routes are unknown. Do not print raw events.'}
files={'a':'source.el','b':'original-gates.log','c':'events.json'}
handles={'a':'source','b':'logs','c':'events'}
skills={'a':'definition-callers','b':'gate-summary','c':'regexp-census'}
if a.input_dir:
    inputs={}
    for task in ([a.task] if a.task else questions):
        target=out/files[task]
        if target != (a.input_dir/files[task]).resolve():
            shutil.copyfile(a.input_dir/files[task],target)
        inputs[handles[task]]={'path':str(target),'export':True}
    (out/'config.json').write_text(json.dumps({'state_root':str(out/'state'),'inputs':inputs}))
def codex_limits():
    # Only the Codex process is exempt; MCP launchers and prompt-directed helpers
    # apply their own 8 GiB cap. Do not set a hard AS cap on this Python runner.
    resource.setrlimit(resource.RLIMIT_AS,(resource.RLIM_INFINITY,resource.RLIM_INFINITY))
base=[a.codex,'exec','-m','gpt-6.1-sol','-c','model_reasoning_effort="high"','-c','approval_policy="never"','--sandbox','workspace-write','--skip-git-repo-check','--json','-C',str(out)]
for name in ['context7','emacs-eval','node_repl','serena','anvil-standalone']:
    base+=['-c',f'mcp_servers.{name}.enabled=false']
results=[]
def run(task,arm,repeat):
    label=f'{task}-{arm}-{repeat}'
    prompt=f'Input file: {out/files[task]}.\n{questions[task]}\nBe exact. Use efficient local filtering. Give the answer only; do not inspect unrelated files or configuration. Input is fully exportable. Every helper must inherit ulimit -v 8388608. Use lane-local temporary files only; no /tmp. CPU affinity is already set.'
    cmd=base.copy()+['-c','mcp_servers.anvil-code-mode.command="bash"']
    if arm=='mcp':
        cmd+=['-c','mcp_servers.anvil-code-mode.tools.anvil-code-run.approval_mode="approve"'];cmd+=['-c','mcp_servers.anvil-code-mode.command="bash"','-c','mcp_servers.anvil-code-mode.enabled=true','-c',f'mcp_servers.anvil-code-mode.args={json.dumps([str(repo/"code-mode/lane-launch.sh"),str(out/"config.json"),str(a.cpu)])}','-c','mcp_servers.anvil-code-mode.tools.anvil-code-run.approval_mode="approve"']
        prompt+=f'\nUse anvil-code-run MCP with skill={skills[task]}, handle={handles[task]}. definition-callers requires symbol. Do not read the input with shell.'
    else:
        cmd+=['-c','mcp_servers.anvil-code-mode.enabled=false']
        if arm=='shell-skill':
            prompt+=f'\nUse the shell command {repo}/code-mode/bin/anvil-skill {skills[task]} FILE'+(' SYMBOL' if task=='a' else '')+' --state-root '+str(out/'cli-state')+'. It returns complete JSON. Do not read input by other means.'
        else:
            prompt+='\nUse ordinary shell tools, rg/grep or a short local script. Do not use code-mode skills or MCP.'
    start=time.monotonic()
    with (out/(label+'.jsonl')).open('w') as log, (out/(label+'.stderr')).open('w') as err:
        r=subprocess.run(cmd+[prompt],stdin=subprocess.DEVNULL,stdout=log,stderr=err,timeout=1200,preexec_fn=codex_limits)
    usage={};calls=[];answers=[]
    for line in (out/(label+'.jsonl')).open():
        v=json.loads(line)
        if v.get('type')=='turn.completed': usage=v['usage']
        if v.get('type')=='item.completed':
            item=v['item']; typ=item.get('type')
            if typ in ('command_execution','mcp_tool_call','tool_call','custom_tool_call'): calls.append(item)
            if typ=='agent_message': answers.append(item.get('text',''))
    row=dict(task=task,arm=arm,repeat=repeat,exit=r.returncode,seconds=round(time.monotonic()-start,1),usage=usage,calls=len(calls),tokens=usage.get('input_tokens',0)-usage.get('cached_input_tokens',0)+usage.get('output_tokens',0))
    (out/(label+'-answer.txt')).write_text('\n'.join(answers));results.append(row)
    (out/'live-results.json').write_text(json.dumps(results,indent=2));print(json.dumps(row),flush=True)
    if r.returncode or not usage: raise SystemExit('Trial failed: '+label)
for task in ([a.task] if a.task else questions):
    arms=[a.arm] if a.arm else ['shell','mcp','shell-skill']
    if a.repeats is not None:
        for repeat_index in range(1,a.repeats+1):
            for arm in arms: run(task,arm,repeat_index)
        continue
    for arm in arms: run(task,arm,1)
    group=[r for r in results if r['task']==task]
    # Repeat each arm involved in any pair within 20%; elapsed time is not evidence.
    repeat=set()
    for x in group:
        for y in group:
            if x['arm']!=y['arm'] and max(x['tokens'],y['tokens'])<=1.2*min(x['tokens'],y['tokens']): repeat.update([x['arm'],y['arm']])
    for arm in arms:
        if arm in repeat: run(task,arm,2)
