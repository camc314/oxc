"""Export the same production code without extra cfg(test) modules. Preserve every original ref."""
from pathlib import Path
import os,subprocess,tempfile
root=Path('/workspace')
repo=root/'oxc'
out=root/'review'
out.mkdir(exist_ok=True)

def git(*args,data=None):
    return subprocess.check_output(['git','-C',str(repo),*args],input=data,env=env)

def text(*args):
    return git(*args).decode().strip()

env=os.environ.copy()
base='f6bebcc93578755daa0e9701e19090cefb0fd284'
alternate=text('rev-parse','--path-format=absolute','--git-path','objects')
with tempfile.TemporaryDirectory(dir=str(root)) as td:
    objects=Path(td)/'objects'
    objects.mkdir()
    env.update(GIT_INDEX_FILE=str(Path(td)/'idx'),GIT_OBJECT_DIRECTORY=str(objects),GIT_ALTERNATE_OBJECT_DIRECTORIES=alternate)
    for name in ['keyword-edges','combined','raw-reader-stack','simd-identifier-scan']:
        simd=name=='simd-identifier-scan'
        path='crates/oxc_parser/src/lexer/'+('identifier' if simd else 'keyword')+'.rs'
        marker=(b'\n#[cfg(all(test, target_arch = "x86_64", target_feature = "sse2"))]\nmod test {' if simd else b'\n#[cfg(test)]\nmod tests {')
        tip=text('rev-parse','perf/'+name)
        original=git('show',tip+':'+path)
        assert original.count(marker)==1 and marker not in git('show',base+':'+path)
        prod,tests=original.split(marker)
        assert tests.count(b'#[test]')==1 and tests.endswith(b'}\n') and prod.endswith(b'}\n')
        git('read-tree',tip)
        blob=text('rev-parse',tip+':'+path)
        new=git('hash-object','-w','--stdin',data=prod).decode().strip()
        git('update-index','--cacheinfo','100644',new,path)
        tree=text('write-tree')
        assert text('diff','--name-only',tree,tip)==path
        assert git('show',tree+':'+path)+marker+tests==git('cat-file','blob',blob)
        diff=git('diff','--cached','--binary',base)
        assert b'+    #[test]' not in diff
        git('read-tree',base)
        git('apply','--cached','--whitespace=error','-',data=diff)
        assert text('write-tree')==tree
        (out/(name+'.diff')).write_bytes(diff)
        print(name,tip,tree,'verified',path,'only omitted the final test module')
