#!/usr/bin/env python3
"""Lane-local MCP bootstrap and fail-closed Linux batch worker supervisor.
Owner config: {state_root, inputs: {handle: {path, export: true}}}.
Never grant secret-bearing inputs: arbitrary programs can encode any input.
"""
import argparse
import ctypes
import ctypes.util
import fcntl
import functools
import hashlib
import json
import os
from pathlib import Path
import re
import resource
import secrets
import selectors
import shutil
import signal
import subprocess
import sys
import time

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import broker  # noqa: E402
import confine  # noqa: E402
CATALOG = json.loads((HERE / 'api.json').read_text())
REVISION = hashlib.sha256((HERE/'api.json').read_bytes() + (HERE/'worker.el').read_bytes() + (HERE/'api.el').read_bytes()).hexdigest()
POLICY = hashlib.sha256(b''.join(hashlib.sha256((HERE/name).read_bytes()).digest() for name in
                                 ('server.py','confine.py','broker.py','policy.py','tool_host.py','tool-host.el'))).hexdigest()
DESCRIPTION_BYTES = 2400
NESTED_HELP = '\n'.join([
    'Programs may call read-only tools on granted roots; paths are "ROOT:relative". '
    'JSON tools return data, others strings; failures signal errors. (anvil-api-search "text") gives docs.',
    *(entry['signature'] for entry in CATALOG if entry.get('tool')),
    'file-read text: (plist-get (car (read-from-string R)) :content). Data is alists and vectors: git-log rows have '
    'hash, date, author, subject; git-diff-names is a vector of paths; defs-search rows have kind, name, file, line, end-line. '
    'List all files: git-diff-names :from "4b825dc642cb6eb9a060e54bf8d69288fbee4904" (the empty tree) :to "HEAD".'])
TOOLS = [
 {'name':'anvil-code-run',
  'description':'One-call summaries. skill: gate-summary (all suite counts, failing names, comparison counts), regexp-census (all corpus/API/route counts and unique patterns), definition-callers (definition spans and call locations; needs symbol). Pass handle. Or pass one Elisp program. No discovery needed. Skills use a fixed 16384-byte reply budget and 30-second deadline; omit output_bytes and deadline. Complete results include complete:true; unknown counts are null and need no follow-up.\n'+NESTED_HELP,
  'inputSchema':{'type':'object','properties':{'skill':{'type':'string','enum':['gate-summary','regexp-census','definition-callers']},'handle':{'type':'string'},'symbol':{'type':'string'},'program':{'type':'string','maxLength':32768},'workspace':{'type':'string'},'expected_revision':{'type':'string','description':'Hash of this tool API, not a git revision; omit.'},'output_bytes':{'type':'integer','description':'Program only: 512–16384 bytes. Ignored for skills; omit.'},'deadline':{'type':'integer','description':'Program only: 1–30 seconds. Ignored for skills; omit.'}},'additionalProperties':False}}]

class RequestError(ValueError):
    """Static, safe-to-export correction for malformed task requests."""

def encode(x):
    return json.dumps(x, ensure_ascii=False, separators=(',', ':'))

@functools.lru_cache(maxsize=4)
def nix_closure(emacs):
    tool=shutil.which('nix-store') or '/nix/var/nix/profiles/default/bin/nix-store'
    try:
        done=subprocess.run([tool,'--query','--requisites',str(emacs)],stdin=subprocess.DEVNULL,
                            capture_output=True,text=True,timeout=20,check=True)
    except (OSError,subprocess.SubprocessError) as error:
        raise RuntimeError('nix closure unavailable') from error
    paths=done.stdout.split()
    if not paths or any(not p.startswith('/nix/store/') for p in paths):
        raise RuntimeError('nix closure unavailable')
    return tuple(paths)

def emacs_runtime(emacs):
    """Return bwrap arguments exposing only the installation that owns EMACS."""
    if Path('/nix/store') in emacs.parents:
        # Expose the package closure, not the whole store: other store paths may
        # hold the owner's configuration.
        return [arg for path in nix_closure(emacs) for arg in ('--ro-bind',path,path)]
    prefix=emacs.parent.parent
    args=['--ro-bind',str(emacs),str(emacs)]
    for part in ('share','libexec','lib'):
        path=prefix/part/'emacs'
        # /usr/lib is already mounted read-only for the shared libraries.
        if path.is_dir() and Path('/usr/lib') not in path.parents:
            args+=['--ro-bind',str(path),str(path)]
    native=sorted((prefix/'lib'/'emacs').glob('*/native-lisp'))
    if len(native)==1:
        args+=['--setenv','EMACSNATIVELOADPATH',str(native[0])]
    return args

def seccomp():
    """Export a kernel filter: no forks, sockets, ptrace, mount or kernel APIs."""
    lib = ctypes.CDLL(ctypes.util.find_library('seccomp'), use_errno=True)
    lib.seccomp_init.restype = ctypes.c_void_p
    lib.seccomp_init.argtypes = [ctypes.c_uint32]
    lib.seccomp_syscall_resolve_name.argtypes = [ctypes.c_char_p]
    lib.seccomp_rule_add.argtypes = [ctypes.c_void_p,ctypes.c_uint32,ctypes.c_int,ctypes.c_uint]
    lib.seccomp_export_bpf.argtypes = [ctypes.c_void_p,ctypes.c_int]
    lib.seccomp_release.argtypes = [ctypes.c_void_p]
    ctx = lib.seccomp_init(0x7fff0000)
    if not ctx:
        raise RuntimeError('seccomp unavailable')
    fd = os.memfd_create('code-policy')
    try:
        for name in ('clone','clone3','fork','vfork','socket','socketpair','ptrace','mount','umount2','unshare','setns','bpf','keyctl','process_vm_readv','process_vm_writev','execveat','io_uring_setup'):
            num = lib.seccomp_syscall_resolve_name(name.encode())
            if num >= 0 and lib.seccomp_rule_add(ctx,0x50001,num,0) != 0:
                raise RuntimeError('seccomp rule failed')
        if lib.seccomp_export_bpf(ctx,fd) != 0:
            raise RuntimeError('seccomp export failed')
        os.lseek(fd,0,0)
        return fd
    except BaseException:
        os.close(fd)
        raise
    finally:
        lib.seccomp_release(ctx)

def open_input(path):
    """Resolve an owner-selected parent, then open every component NOFOLLOW."""
    path=Path(path)
    path=path.parent.resolve()/path.name
    directory=os.open('/',os.O_RDONLY|os.O_DIRECTORY)
    try:
        for part in path.parts[1:-1]:
            child=os.open(part,os.O_RDONLY|os.O_DIRECTORY|os.O_NOFOLLOW,dir_fd=directory)
            os.close(directory); directory=child
        return os.open(path.name,os.O_RDONLY|os.O_NOFOLLOW|os.O_NONBLOCK,dir_fd=directory)
    finally:
        os.close(directory)

def disk_budget(path):
    total=count=0
    for base,dirs,files in os.walk(path,followlinks=False):
        count+=len(dirs)+len(files)
        if count>4096: return False
        for name in files:
            total+=os.lstat(Path(base)/name).st_size
            if total>256*1024*1024: return False
    return True

class Server:
    def __init__(self, config):
        self.config = config
        if config.get('backend', 'emacs') not in ('emacs', 'nelisp'):
            raise ValueError('unknown backend')
        self.root = Path(config['state_root']).resolve()
        self.root.mkdir(mode=0o700, parents=True, exist_ok=True)
        if self.root.is_symlink() or self.root.stat().st_mode & 0o077:
            raise ValueError('state_root must be private (0700)')
        self.nested = 'roots' in config
        self.roots = broker.exported_roots(config, self.root)
        self.budgets = broker.budgets(config)
        self.input_hashes = {}
        for handle, grant in config.get('inputs',{}).items():
            if grant.get('export') is True:
                path=Path(grant['path'])
                path=path.parent.resolve()/path.name
                if path.is_file() and not path.is_symlink():
                    self.input_hashes[handle]=hashlib.sha256(path.read_bytes()).hexdigest()
        self.owner = hashlib.sha256((encode(config)+encode(self.input_hashes)+encode(self.roots)).encode()).hexdigest()

    def revoke(self, workspace):
        if not re.fullmatch('[a-f0-9]{32}',workspace):
            raise ValueError('invalid workspace')
        target=self.root/workspace
        if target.is_symlink(): raise ValueError('invalid workspace')
        if target.exists(): shutil.rmtree(target)

    def tools(self):
        """TOOLS with the granted root names, never their paths."""
        if not self.roots:
            return TOOLS
        text = TOOLS[0]['description'] + '\nRoots: ' + ', '.join(sorted(self.roots))
        return [dict(TOOLS[0], description=text.encode()[:DESCRIPTION_BYTES].decode(errors='ignore'))]

    def prune(self):
        for target in self.root.iterdir():
            # A killed server can leave a tool host scratch behind.
            if re.fullmatch('host-[a-f0-9]{16}',target.name) and time.time()-target.stat().st_mtime>86400:
                shutil.rmtree(target)
            if re.fullmatch('[a-f0-9]{32}',target.name) and not target.is_symlink() and time.time()-target.stat().st_mtime>86400:
                with (target/'lock').open('w') as lock:
                    try: fcntl.flock(lock,fcntl.LOCK_EX|fcntl.LOCK_NB)
                    except BlockingIOError: continue
                    shutil.rmtree(target)

    def discover(self, query, source=False):
        if not isinstance(query,str) or len(query)>1024 or type(source) is not bool:
            raise ValueError('invalid search')
        hits=[]
        for entry in CATALOG:
            if query.lower() in encode(entry).lower():
                e=dict(name=entry['name'],call=entry['signature'])
                if source:
                    # Phase 1's three helpers share one small source module.
                    e['source']=(HERE/'worker.el').read_text().split('(defun anvil-code-main')[0]
                    e['revision']=REVISION
                    e['source_sha256']=hashlib.sha256(e['source'].encode()).hexdigest()
                hits.append(e)
        return hits[:20]

    def run(self, program=None, workspace=None, expected_revision=None, output_bytes=None, deadline=30,
            skill=None, handle=None, symbol=None):
        if skill is not None:
            if program is not None or skill not in {'gate-summary','regexp-census','definition-callers'}:
                raise RequestError('Choose skill or program. Skills: gate-summary, regexp-census, definition-callers.')
            if not isinstance(handle,str) or not re.fullmatch('[A-Za-z0-9_-]+',handle):
                raise RequestError('Pass handle matching a configured input grant.')
            if skill == 'definition-callers' and not isinstance(symbol,str):
                raise RequestError('definition-callers needs symbol: exact Lisp function name.')
            program='(anvil-task-run '+ ' '.join(json.dumps(v,ensure_ascii=False) if v is not None else 'nil' for v in (skill,handle,symbol))+')'
        elif handle is not None or symbol is not None:
            raise RequestError('Pass skill with handle, or program alone.')
        output_bytes = output_bytes if output_bytes is not None else (16384 if skill else 4096)
        if not isinstance(program,str) or len(program.encode())>32768:
            raise RequestError('Pass one Elisp program (at most 32768 bytes), or skill and handle.')
        if skill:
            # Task summaries choose their own full-answer budget. In particular,
            # oversized model-supplied limits must not turn one call into a retry.
            output_bytes, deadline = 16384, 30
        else:
            if type(output_bytes) is not int or not 512<=output_bytes<=16384:
                raise RequestError('Set output_bytes to an integer from 512 to 16384, or omit it.')
            if type(deadline) is not int or not 1<=deadline<=30:
                raise RequestError('Set deadline to an integer from 1 to 30 seconds, or omit it.')
        if expected_revision and expected_revision != REVISION:
            return {'status':'stale-api'}
        fresh=workspace is None
        workspace=workspace or secrets.token_hex(16)
        if not re.fullmatch('[a-f0-9]{32}',workspace):
            return {'status':'stale-workspace'}
        ws=self.root/workspace
        if fresh:
            ws.mkdir(mode=0o700)
            (ws/'identity').write_text(encode([self.owner,REVISION,POLICY]))
        if (not ws.is_dir() or ws.is_symlink() or not (ws/'identity').is_file() or
            (ws/'identity').read_text()!=encode([self.owner,REVISION,POLICY]) or
            time.time()-ws.stat().st_mtime>86400):
            return {'status':'stale-workspace'}
        with (ws/'lock').open('w') as lock:
            try:
                fcntl.flock(lock,fcntl.LOCK_EX|fcntl.LOCK_NB)
            except BlockingIOError:
                return {'status':'busy'}
            if sum(p.stat().st_size for p in ws.rglob('*') if p.is_file())>256*1024*1024:
                return {'status':'resource-limit'}
            os.utime(ws,None)
            result = self._execute(ws,program,output_bytes,deadline)
            if skill:
                result['complete'] = result['status']=='ok' and not result['truncated']
            return result

    def _execute(self, ws, program, cap, deadline):
        start=time.monotonic()
        run=secrets.token_hex(8)
        rd=ws/run
        rd.mkdir(mode=0o700)
        inputs=rd/'inputs'; inputs.mkdir(mode=0o700)
        scratch=ws/'files'; scratch.mkdir(mode=0o700,exist_ok=True)
        for name in ('result','truncated','nested-error'):
            (scratch/name).unlink(missing_ok=True)
        request={'program':program,'output_bytes':cap}
        channel=None
        if self.nested:
            request['nested']=True
            channel=broker.Broker(self.roots,self.budgets,self.root/('host-'+run),
                                  rd/'journal.jsonl',start+deadline)
        req=rd/'request.json'; req.write_text(encode(request))
        status='confinement-unavailable'; output=''; truncated=False
        fd=None
        try:
            for handle, grant in self.config.get('inputs',{}).items():
                if not re.fullmatch('[A-Za-z0-9_-]+',handle) or grant.get('export') is not True:
                    raise ValueError('privacy export denied')
                # Open once with NOFOLLOW, then copy: worker cannot race path resolution.
                path=Path(grant['path'])
                path=path.parent.resolve()/path.name
                if path.is_symlink():
                    raise ValueError('symlink input denied')
                src=open_input(path)
                with os.fdopen(src,'rb') as f:
                    import stat
                    if not stat.S_ISREG(os.fstat(f.fileno()).st_mode) or os.fstat(f.fileno()).st_size>64*1024*1024:
                        raise ValueError('input limit')
                    with (inputs/handle).open('wb') as dst:
                        shutil.copyfileobj(f,dst,1024*1024)
                if hashlib.sha256((inputs/handle).read_bytes()).hexdigest()!=self.input_hashes.get(handle):
                    raise ValueError('input changed; restart server')
            fd=seccomp()
            emacs=Path(shutil.which('emacs') or '/unavailable-emacs').resolve()
            cmd=[*confine.launcher(),'--die-with-parent','--new-session','--cap-drop','ALL','--clearenv',
                 '--setenv','HOME','/workspace','--setenv','LC_ALL','C.UTF-8',
                 '--ro-bind','/usr/lib','/usr/lib','--symlink','usr/lib','/lib',
                 '--ro-bind','/usr/lib64','/usr/lib64','--symlink','usr/lib64','/lib64',
                 *emacs_runtime(emacs),
                 '--ro-bind',str(HERE/'worker.el'),'/worker.el',
                 '--ro-bind',str(HERE/'api.el'),'/api.el',
                 '--ro-bind',str(req),'/request.json','--ro-bind',str(inputs),'/inputs',
                 '--bind',str(scratch),'/workspace','--chdir','/workspace',
                 '--dev','/dev','--proc','/proc','--seccomp',str(fd),str(emacs),'-Q','--batch','-l','/worker.el']
            if self.config.get('backend')=='nelisp':
                binary=Path(self.config['nelisp_binary']).resolve(strict=True)
                dump=Path(self.config['nelisp_dump']).resolve(strict=True)
                # Only the executable and dump enter the runtime profile, never
                # the owner checkout. Keep the dump's executable-relative layout.
                cmd=[*confine.launcher(),'--die-with-parent','--new-session','--cap-drop','ALL','--clearenv',
                     '--setenv','HOME','/workspace','--setenv','LC_ALL','C.UTF-8',
                     '--ro-bind','/usr/lib','/usr/lib','--symlink','usr/lib','/lib',
                     '--ro-bind','/usr/lib64','/usr/lib64','--symlink','usr/lib64','/lib64',
                     '--ro-bind',str(binary),'/runtime/target/nelisp',
                     '--ro-bind',str(dump),'/runtime/build/nemacs-runtime.dump',
                     '--ro-bind',str(HERE/'worker.el'),'/worker.el',
                     '--ro-bind',str(HERE/'api.el'),'/api.el',
                     '--ro-bind',str(req),'/request.json','--ro-bind',str(inputs),'/inputs',
                     '--bind',str(scratch),'/workspace','--chdir','/workspace',
                     '--dev','/dev','--proc','/proc','--seccomp',str(fd),
                     '/runtime/target/nelisp','-Q','--batch','-l','/worker.el']
            def limits():
                resource.setrlimit(resource.RLIMIT_AS,(8388608*1024,)*2)
                resource.setrlimit(resource.RLIMIT_CPU,(10,10))
                resource.setrlimit(resource.RLIMIT_FSIZE,(1024*1024,)*2)
                resource.setrlimit(resource.RLIMIT_CORE,(0,0))
                os.umask(0o077)
            with (rd/'stderr').open('wb') as err:
                proc=subprocess.Popen(cmd,stdin=subprocess.PIPE if channel else subprocess.DEVNULL,
                                      stdout=subprocess.PIPE,stderr=err,
                                      start_new_session=True,pass_fds=(fd,),preexec_fn=limits,env={})
                sel=selectors.DefaultSelector(); sel.register(proc.stdout,selectors.EVENT_READ)
                captured=0; checked=time.monotonic(); writing=False
                if channel:
                    os.set_blocking(proc.stdin.fileno(),False)
                    os.set_blocking(proc.stdout.fileno(),False)
                try:
                    while proc.poll() is None:
                        if time.monotonic()-start>deadline:
                            status='timeout'; break
                        if time.monotonic()-checked>.2:
                            checked=time.monotonic()
                            if not disk_budget(ws):
                                status='resource-limit'; break
                        if channel and writing != bool(channel.output):
                            writing = not writing
                            if writing: sel.register(proc.stdin,selectors.EVENT_WRITE)
                            else: sel.unregister(proc.stdin)
                        for key,_ in sel.select(.02):
                            if key.fileobj is proc.stdin:
                                channel.flush(key.fd); continue
                            data=os.read(key.fileobj.fileno(),4096)
                            if not data: sel.unregister(key.fileobj)
                            captured+=channel.feed(data) if channel else len(data)
                        if captured>cap:
                            status='output-truncated'; truncated=True; break
                    else:
                        status='ok' if proc.returncode==0 else ('resource-limit' if proc.returncode<0 else 'worker-crash')
                        if channel:
                            # Frames still in the pipe count as much as earlier ones.
                            try:
                                while data:=os.read(proc.stdout.fileno(),4096):
                                    captured+=channel.feed(data)
                            except BlockingIOError: pass
                            captured+=channel.finish()
                            if captured>cap:
                                status='output-truncated'; truncated=True
                except broker.Fatal as fatal:
                    status=fatal.status
                finally:
                    try: os.killpg(proc.pid,signal.SIGKILL)
                    except ProcessLookupError: pass
                    proc.wait(); proc.stdout.close(); sel.close()
                    if proc.stdin: proc.stdin.close()
            result=scratch/'result'
            if status=='worker-crash' and proc.returncode>0 and not os.path.lexists(result):
                # The launcher reports its own setup failures before the worker starts.
                with (rd/'stderr').open('rb') as f:
                    if f.readline(4096).startswith(confine.SETUP_ERRORS): status='confinement-unavailable'
            if status=='ok' and result.is_file() and not result.is_symlink():
                with result.open('rb') as f: raw=f.read(cap+1)
                output=raw[:cap].decode('utf-8',errors='ignore')
                truncated=len(raw)>cap or (scratch/'truncated').exists()
                if output=='worker-error': status='worker-error'
            elif status=='ok': status='worker-crash'
        except ValueError:
            status='policy-denied'
        except (OSError,RuntimeError,TypeError):
            status='confinement-unavailable'
        finally:
            if fd is not None: os.close(fd)
            if channel: channel.close()
        # Errors never reflect program/input/stderr. Entire JSON envelope is bounded.
        envelope=dict(status=status,workspace=ws.name,output=output,truncated=truncated,
                      duration_ms=round((time.monotonic()-start)*1000))
        if channel and channel.calls:
            envelope['nested_calls']=channel.calls
            if channel.failed: envelope['nested_failed']=channel.failed
        if channel and status=='worker-error':
            # The worker only names one of its own failed calls; the text is ours.
            marker=scratch/'nested-error'
            try:
                # The worker owns this path: never follow it or wait on a FIFO.
                if marker.is_file() and not marker.is_symlink():
                    with marker.open('rb') as f: failure=channel.errors.get(int(f.read(8)))
                    if failure: envelope['nested_error']=failure
            except (OSError,ValueError): pass
        while len(encode(envelope).encode())>cap:
            envelope['output']=envelope['output'][:max(0,len(envelope['output'])-128)]
            envelope['truncated']=True
        if envelope['truncated'] and envelope['status']=='ok': envelope['status']='output-truncated'
        if status != 'ok' or envelope['truncated']:
            # Fixed guidance never echoes worker input, stderr, or host paths.
            envelope['next'] = {
                'worker-error':'Use skill and handle for built-in summaries; otherwise fix the single Elisp expression.',
                'policy-denied':'Ask the owner to check the configured export grant and immutable input snapshot.',
                'confinement-unavailable':'Ask the owner to check bubblewrap, seccomp and the runtime; do not retry the program.',
                'timeout':'Reduce the program work; built-in summaries accept deadline up to 30 seconds.',
                'nested-budget':'Nested call or byte budget exceeded; make fewer or smaller calls, for example page with limit.',
                'nested-violation':'The program broke the call channel; use the anvil-api wrappers and do not write to stdout.',
                'nested-host':'The tool host failed; report it to the owner if it repeats.',
            }.get(status,'Inspect status; do not treat this output as a complete result.')
            if envelope['truncated']:
                envelope['next']='Output incomplete. Increase output_bytes to 16384, or aggregate/filter the program result.'
            while len(encode(envelope).encode()) > cap and envelope['output']:
                envelope['output']=envelope['output'][:-128]
                envelope['truncated']=True
        return envelope

    def call(self,name,args):
        if name=='anvil-code-run': return self.run(**args)
        if name=='anvil-code-search': return self.discover(**args)
        raise ValueError('unknown tool')

def main():
    parser=argparse.ArgumentParser(__doc__)
    parser.add_argument('--config',type=Path,required=True)
    parser.add_argument('--once',action='store_true')
    parser.add_argument('--revoke',help='Owner-only local workspace revocation')
    parser.add_argument('--prune',action='store_true',help='Delete expired idle workspaces')
    parser.add_argument('--server-id',default='anvil-code-mode',choices=['anvil-code-mode'])
    args=parser.parse_args()
    server=Server(json.loads(args.config.read_text()))
    if args.revoke:
        server.revoke(args.revoke); return
    if args.prune:
        server.prune(); return
    if args.once:
        request=json.loads(sys.stdin.buffer.read(65537))
        print(encode(server.call(request['name'],request['arguments'])))
        return
    while True:
        line=sys.stdin.buffer.readline(65537)
        if not line: break
        request = {}
        rid = None
        try:
            if len(line)>65536: raise ValueError('request limit')
            request=json.loads(line)
            if not isinstance(request,dict): raise ValueError('request object required')
            method=request.get('method'); rid=request.get('id')
            if rid is None: continue
            if len(str(rid))>40: raise ValueError('id limit')
            if method=='initialize':
                result={'protocolVersion':'2024-11-05','capabilities':{'tools':{}},'serverInfo':{'name':args.server_id,'version':'1'}}
            elif method=='tools/list': result={'tools':server.tools()}
            elif method=='tools/call':
                params=request['params']; value=server.call(params['name'],params.get('arguments',{}))
                result={'content':[{'type':'text','text':encode(value)}]}
            elif method=='ping': result={}
            else: raise ValueError('unsupported method')
            response={'jsonrpc':'2.0','id':rid,'result':result}
            if method=='tools/call' and params['name']=='anvil-code-run':
                cap=16384 if params.get('arguments',{}).get('skill') else params.get('arguments',{}).get('output_bytes',4096)
                while len(encode(response).encode())>cap and value.get('output'):
                    value['output']=value['output'][:-64]
                    value['truncated']=True
                    value['status']='output-truncated'
                    if 'complete' in value: value['complete']=False
                    result['content'][0]['text']=encode(value)
        except RequestError as exc:
            response={'jsonrpc':'2.0','id':rid,'error':{'code':-32602,'message':str(exc)}}
        except (ValueError,TypeError,KeyError):
            response={'jsonrpc':'2.0','id':rid,'error':{'code':-32602,'message':'Invalid request: check tool name and argument names/types against tools/list.'}}
        print(encode(response),flush=True)
if __name__=='__main__': main()
