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
    def test_generated_schemas(self):
        self.assertEqual(json.loads((cm.HERE/'tools.json').read_text()),cm.TOOLS)
if __name__=='__main__':unittest.main()
