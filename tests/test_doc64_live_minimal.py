"""Exercise single-arm selection without spending live model tokens."""
import json
import os
from pathlib import Path
import resource
import runpy
import tempfile
from types import SimpleNamespace
import unittest
from unittest.mock import patch


class LiveMinimalTest(unittest.TestCase):
    def test_three_mcp_b_runs_and_codex_memory_exception(self):
        Path('.lane-tmp').mkdir(exist_ok=True)
        with tempfile.TemporaryDirectory(dir='.lane-tmp') as directory:
            root=Path(directory).resolve(); source=root/'input';source.mkdir()
            (source/'original-gates.log').write_text('gate report: done (ran 1, failed 0, skipped 0)\n')
            commands=[]
            def run(command, **kwargs):
                commands.append(command)
                self.assertIn('mcp_servers.anvil-code-mode.tools.anvil-code-run.approval_mode="approve"',command)
                self.assertIn('skill=gate-summary, handle=logs',command[-1])
                self.assertEqual(kwargs['preexec_fn'].__name__,'codex_limits')
                kwargs['preexec_fn']()
                for event in [dict(type='item.completed',item=dict(type='mcp_tool_call')),
                              dict(type='turn.completed',usage=dict(input_tokens=100,cached_input_tokens=20,output_tokens=5))]:
                    kwargs['stdout'].write(json.dumps(event)+'\n')
                return SimpleNamespace(returncode=0)
            argv=['live_minimal.py','--out',str(root/'out'),'--input-dir',str(source),
                  '--codex','/unused/codex','--cpu', os.environ.get('ANVIL_LANE_CPUS', '10').split(',')[0],'--task','b','--arm','mcp','--repeats','3']
            with patch('sys.argv',argv), patch('subprocess.run',side_effect=run), \
                 patch('resource.getrlimit',return_value=(resource.RLIM_INFINITY,)*2), \
                 patch('resource.setrlimit') as limits, patch.dict('os.environ'), \
                 patch('os.sched_setaffinity'), patch('builtins.print'):
                runpy.run_path(str(Path(__file__).resolve().parents[1]/'benchmarks/doc64/live_minimal.py'))
            self.assertEqual(len(commands),3)
            rows=json.loads((root/'out/live-results.json').read_text())
            self.assertEqual([(r['task'],r['arm'],r['repeat'],r['calls']) for r in rows],
                             [('b','mcp',i,1) for i in (1,2,3)])
            self.assertEqual(limits.call_args_list[0].args,
                             (resource.RLIMIT_AS,(8388608*1024,resource.RLIM_INFINITY)))
            for call in limits.call_args_list[1:]:
                self.assertEqual(call.args,(resource.RLIMIT_AS,(resource.RLIM_INFINITY,)*2))
