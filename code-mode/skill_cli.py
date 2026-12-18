#!/usr/bin/env python3
"""Same confined task skills as MCP, without MCP discovery or schema overhead."""
import argparse
import json
import os
from pathlib import Path
import tempfile
from server import Server

def main():
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument('skill',choices=['gate-summary','regexp-census','definition-callers'])
    p.add_argument('file',type=Path)
    p.add_argument('symbol',nargs='?')
    p.add_argument('--state-root',type=Path,default=Path('.lane-tmp/anvil-skill'))
    a=p.parse_args()
    a.state_root.mkdir(mode=0o700,parents=True,exist_ok=True)
    os.environ['TMPDIR']=str(a.state_root.resolve())
    with tempfile.TemporaryDirectory(dir=a.state_root) as state:
        s=Server({'state_root':state,'inputs':{'input':{'path':str(a.file.absolute()),'export':True}}})
        r=s.run(skill=a.skill,handle='input',symbol=a.symbol)
        if r['status']=='ok' and not r['truncated']:
            print(r['output'])
        else:
            print(json.dumps(r,separators=(',',':')))
            raise SystemExit(1)
if __name__=='__main__': main()
