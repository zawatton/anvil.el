"""Focused supervisor contract tests; run under the lane's CPU/memory limits."""
import importlib.util
import json
import os
from pathlib import Path
import subprocess
import unittest
from unittest.mock import patch
spec=importlib.util.spec_from_file_location('code_mode',Path(__file__).resolve().parents[1]/'code-mode/server.py')
cm=importlib.util.module_from_spec(spec);spec.loader.exec_module(cm)
class SupervisorTest(unittest.TestCase):
    def setUp(self):
        self.root=Path('.lane-tmp')/('supervisor-'+os.urandom(8).hex())
        self.root.mkdir(mode=0o700)
        self.config={'state_root':str(self.root.resolve()),'inputs':{}}
        if os.environ.get('CODE_MODE_NELISP_CONFIG'):
            runtime=json.loads(Path(os.environ['CODE_MODE_NELISP_CONFIG']).read_text())
            self.config.update({k:runtime[k] for k in ('backend','nelisp_binary','nelisp_dump')})
        self.server=cm.Server(self.config)
    def grant(self, handle, text):
        path=self.root/handle
        path.write_text(text)
        self.server=cm.Server({'state_root':str(self.root.resolve()),
                              'inputs':{handle:{'path':str(path.resolve()),'export':True}}})
        return path
    def test_task_gate_complete(self):
        self.grant('logs', '=== ert ===\n   FAILED  3/4 bad/test (0.1 sec)\n   FAILED  bad/test\ngate report: done (ran 4, failed 1, skipped 2)\n=== compare ===\nagreed=226\nparity-failures=3\nstandalone-failures=77\ndisagreements=2\n("/runtime/subr.el" global-set-key ("x") "nil" "t")\n("/runtime/subr.el" global-set-key ("y") "nil" "t")\n=== partial ===\nPASS started\n')
        r=self.server.run(skill='gate-summary',handle='logs')
        self.assertEqual(r['status'],'ok');self.assertFalse(r['truncated'])
        v=json.loads(r['output']);self.assertTrue(v['complete'])
        ert,comparison,partial=v['suites']
        self.assertEqual([ert[k] for k in ['pass','fail','skipped']],[3,1,2])
        self.assertEqual(ert['failing_names'],['bad/test'])
        self.assertIsNone(comparison['pass']);self.assertIsNone(partial['fail'])
        self.assertEqual(comparison['comparison'],{'agreed':226,'parity-failures':3,'standalone-failures':77,'disagreements':2})
        self.assertEqual(comparison['disagreement_names'],['global-set-key'])
    def test_live_timeout_sequence_replay(self):
        # The two real requests that previously received id:null, then timed out.
        self.grant('logs', '=== ert ===\ngate report: done (ran 4, failed 1, skipped 2)\n   FAILED  bad/test\n')
        config=self.root/'config.json';config.write_text(json.dumps(self.server.config))
        arguments=[dict(skill='gate-summary',handle='logs',output_bytes=30000),
                   dict(skill='gate-summary',handle='logs',deadline=60,output_bytes=20000),
                   dict(program='1',output_bytes=30000),
                   dict(program='1',deadline=60),
                   dict(program='1',unknown_argument=True),
                   dict(skill='gate-summary',handle='logs')]
        requests=[dict(jsonrpc='2.0',id=i,method='tools/call',
                       params=dict(name='anvil-code-run',arguments=args))
                  for i,args in enumerate(arguments,1)]
        p=subprocess.run(['python3',str(cm.HERE/'server.py'),'--config',str(config)],
                         input=''.join(json.dumps(r)+'\n' for r in requests),
                         text=True,capture_output=True,timeout=20,check=True)
        replies=[json.loads(line) for line in p.stdout.splitlines()]
        self.assertEqual([r['id'] for r in replies],list(range(1,7)))
        outputs=[]
        for i in (0,1,5):
            value=json.loads(replies[i]['result']['content'][0]['text'])
            self.assertEqual(value['status'],'ok');self.assertTrue(value['complete'])
            self.assertFalse(value['truncated'])
            answer=json.loads(value['output']);self.assertTrue(answer['complete'])
            self.assertEqual(answer['suites'][0]['failing_names'],['bad/test'])
            outputs.append(answer)
        self.assertEqual(outputs[0],outputs[1]);self.assertEqual(outputs[0],outputs[2])
        for i,argument in ((2,'output_bytes'),(3,'deadline')):
            self.assertEqual(replies[i]['error']['code'],-32602)
            self.assertIn(argument,replies[i]['error']['message'])
        self.assertEqual(replies[4]['error']['code'],-32602)

    def test_task_census_all_groups(self):
        events=[['corpus'+str(i),'api','rx'+str(i%3),'native'] for i in range(25)]
        events.append(['corpus0','api','rx0'])
        self.grant('events',json.dumps(events))
        r=self.server.run(skill='regexp-census',handle='events')
        v=json.loads(r['output'])
        self.assertEqual(v['events'],26);self.assertEqual(v['unique_patterns'],3)
        self.assertFalse(v['route_complete']);self.assertEqual(v['group_count'],26)
        self.assertEqual(sum(row[3] for row in v['groups']),26)
        self.assertFalse(r['truncated'])
    def test_task_validation(self):
        for kwargs in [dict(skill='bad',handle='x'),dict(skill='gate-summary'),
                       dict(skill='definition-callers',handle='x'),
                       dict(program='1',skill='gate-summary',handle='x')]:
            with self.assertRaises(cm.RequestError): self.server.run(**kwargs)
    def test_task_cli_matches_mcp(self):
        path=self.grant('source','(defun sample () 1)\n(sample)\n')
        expected=self.server.run(skill='definition-callers',handle='source',symbol='sample')
        r=subprocess.run([str(cm.HERE/'bin/anvil-skill'),'definition-callers',str(path.resolve()),'sample',
                          '--state-root',str(self.root/'cli')],text=True,capture_output=True,timeout=30)
        self.assertEqual(r.returncode,0,r.stderr)
        self.assertEqual(json.loads(r.stdout),json.loads(expected['output']))
    def test_privacy_grant(self):
        self.server.config['inputs']={'secret':{'path':'/etc/passwd','export':False}}
        r=self.server.run('"c2VjcmV0"')
        self.assertEqual(r['status'],'policy-denied')
        self.assertNotIn('passwd',cm.encode(r))
    def test_symlink_input(self):
        (self.root/'link').symlink_to('/etc/passwd')
        self.server.config['inputs']={'secret':{'path':str(self.root/'link'),'export':True}}
        self.assertEqual(self.server.run('1')['status'],'policy-denied')
    def test_fail_closed(self):
        with patch.object(cm,'seccomp',side_effect=RuntimeError()):
            self.assertEqual(self.server.run('1')['status'],'confinement-unavailable')
    def test_busy(self):
        first=self.server.run('1');ws=self.root/first['workspace']
        with (ws/'lock').open('w') as lock:
            cm.fcntl.flock(lock,cm.fcntl.LOCK_EX|cm.fcntl.LOCK_NB)
            self.assertEqual(self.server.run('1',workspace=ws.name)['status'],'busy')
    def test_entire_mcp_unicode_cap(self):
        config=self.root/'config.json';config.write_text(json.dumps(self.config))
        request=dict(jsonrpc='2.0',id=1,method='tools/call',params=dict(name='anvil-code-run',arguments=dict(program='(make-string 10000 ?界)',output_bytes=512)))
        p=subprocess.run(['python3',str(cm.HERE/'server.py'),'--config',str(config)],input=json.dumps(request)+'\n',text=True,capture_output=True,check=True)
        self.assertLessEqual(len(p.stdout.strip().encode()),512)
        value=json.loads(json.loads(p.stdout)['result']['content'][0]['text'])
        self.assertTrue(value['truncated'])
    def test_revoke(self):
        r=self.server.run('1')
        self.server.revoke(r['workspace'])
        self.assertEqual(self.server.run('1',workspace=r['workspace'])['status'],'stale-workspace')
    def test_idle_expiry(self):
        r=self.server.run('1'); ws=self.root/r['workspace']
        os.utime(ws,(0,0)); self.server.prune()
        self.assertFalse(ws.exists())
    def test_short_discovery(self):
        hits=self.server.discover('gate-summary')
        self.assertEqual(hits,[dict(name='gate-summary',call='(anvil-api-gate-summary :handle STRING)')])
        full=self.server.discover('gate-summary',source=True)[0]
        self.assertIn('source',full)
        self.assertEqual(full['revision'],cm.REVISION)
    def test_compact_envelope(self):
        # A NeLisp-only lane must not need GNU Emacs on PATH.
        with patch.object(cm.shutil,'which',return_value=None) if self.config.get('backend')=='nelisp' else patch.dict(os.environ,{}):
            result=self.server.run('(+ 2 3)')
        self.assertEqual(result['status'],'ok')
        self.assertEqual(result['output'],'5')
        self.assertFalse(result['truncated'])
        self.assertEqual(set(result),{'status','workspace','output','truncated','duration_ms'})
    def test_timeout(self):
        self.assertEqual(self.server.run('(while t)',deadline=1)['status'],'timeout')
    def test_runtime_mounts_follow_installation(self):
        prefix=(self.root/'prefix').resolve()
        for d in ('bin','share/emacs','lib/emacs/31.1/native-lisp','share/private'):
            (prefix/d).mkdir(parents=True)
        args=cm.emacs_runtime(prefix/'bin/emacs')
        self.assertEqual([args[i+1] for i,a in enumerate(args) if a=='--ro-bind'],
                         [str(prefix/'bin/emacs'),str(prefix/'share/emacs'),str(prefix/'lib/emacs')])
        self.assertEqual(args[-3:],['--setenv','EMACSNATIVELOADPATH',str(prefix/'lib/emacs/31.1/native-lisp')])
    def test_nix_runtime_exposes_only_the_closure(self):
        emacs=Path('/nix/store/aaa-emacs/bin/emacs')
        done=subprocess.CompletedProcess([],0,'/nix/store/aaa-emacs\n/nix/store/bbb-glibc\n','')
        cm.nix_closure.cache_clear()
        with patch.object(cm.subprocess,'run',return_value=done):
            args=cm.emacs_runtime(emacs)
        self.assertEqual(args[1::3],['/nix/store/aaa-emacs','/nix/store/bbb-glibc'])
        cm.nix_closure.cache_clear()
        with patch.object(cm.subprocess,'run',side_effect=OSError):
            with self.assertRaises(RuntimeError): cm.emacs_runtime(emacs)
        cm.nix_closure.cache_clear()
    def test_generated_schemas(self):
        self.assertEqual(json.loads((cm.HERE/'tools.json').read_text()),cm.TOOLS)
if __name__=='__main__':unittest.main()
