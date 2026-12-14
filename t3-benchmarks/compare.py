import json, os, subprocess, sys, statistics, pathlib, time
os.chdir('/workspace/bench')
tag, n, modes, *versions=sys.argv[1:]
directory=pathlib.Path('/workspace/runs')/tag
directory.mkdir(exist_ok=True)
for mode in modes.split(','):
    rows={v:[] for v in versions}
    name='oxc-parser'+(' (raw transfer)' if mode=='raw' else '')
    ref=json.load(open(f'results/passes/{6 if mode=="raw" else 5}-1.json'))
    for i in range(int(n)):
        shift=(i//2)%len(versions) if os.getenv('ROTATE')=='1' else 0
        order=versions[shift:]+versions[:shift]
        for v in order[::(-1 if i%2 else 1)]:
            path=directory/f'{v}-{mode}-{i}.json'
            env=os.environ.copy()
            if v!='npm':env['OXC']=f'/workspace/builds/{v}/src-js/index.js'
            if not path.exists():
                subprocess.run(['node','--expose-gc',os.getenv('OXC_PASS','bench/local-pass.mjs'),name,path],check=True,env=env)
            data=json.load(open(path))
            assert data['statements']==ref['statements'] and not data['failures'] and len(data['elapsedMs'])==8662
            rows[v].append(data['totalMs'])
            print(tag,mode,i,v,round(data['totalMs'],2),flush=True)
    for v,t in rows.items():
        print(mode,v,'median',round(statistics.median(t),2),'paired median reduction %',round(statistics.median([(1-b/a)*100 for a,b in zip(rows[versions[0]],t)]),2),flush=True)
