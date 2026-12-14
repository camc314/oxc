"""Reconstruct every local perf tip using an isolated index and the mailed patches."""
import tempfile,os,pathlib,re,subprocess
from pathlib import Path
os.chdir('/workspace')
def git(*args,data=None):
 return subprocess.check_output(['git','-C','oxc',*args],input=data,env=env).decode().strip()
with tempfile.TemporaryDirectory(dir='/workspace/scratch') as tmp:
 env=dict(os.environ,GIT_INDEX_FILE=str(Path(tmp)/'index'))
 tips={r.split()[1]:r.split()[0] for r in git('bundle','list-heads','../Oxc-branches.bundle').splitlines()}
 print('Base',git('rev-parse','main'))
 for ref,tip in tips.items():
  name=ref.removeprefix('refs/heads/perf/')
  assert name!=ref
  content=(Path('patches')/(name+'.patch')).read_bytes()
  parts=re.split(rb'(?m)(?=^From [0-9a-f]{40} Mon Sep 17 00:00:00 2001$)',content)
  assert not parts[0]
  git('read-tree','main')
  for patch in parts[1:]:
   git('apply','--cached','-',data=patch)
  tree=git('write-tree')
  assert git('rev-parse',ref)==tip
  assert tree==git('rev-parse',tip+'^{tree}'),name
  print(name,tip,len(parts)-1,'verified',tree)
