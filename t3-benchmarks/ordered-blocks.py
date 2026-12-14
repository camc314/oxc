"""Group adjacent forward and reverse passes to counter launch-order effects."""
import json
import statistics as st
from pathlib import Path

def report(tag,base,candidate,mode,samples):
    assert len(samples)%2==0
    groups = [samples[i:i+2] for i in range(0,len(samples),2)]
    # Divide sums, weighting both directions by their control runtimes.
    changes = [100*(1-(b+d)/(a+c)) for [(a,b),(c,d)] in groups]
    print(tag,base,candidate,mode,len(groups),sum(x>0 for x in changes),
          *[round(x,2) for x in [min(changes), st.median(changes), max(changes)]])

def check(candidate,mode,tags,controls=('head',)):
    for base in controls:
        samples=[]
        for tag,n in tags:
            run=Path('runs')/tag
            log=Path('runs')/(tag+'.log')
            if tag in ('member','idscan'):log=Path(f'runs/{tag}-ab.log')
            assert n%2==0
            order=[[] for _ in range(n)]
            for line in log.read_text().splitlines():
                fields=line.split()
                if fields[:2]==[tag,mode]:
                    order[int(fields[2])].append(fields[3])
            for i in range(n):
                if i%2==0:
                    assert order[i]==order[i+1][::-1]
                times=[]
                for v in (base,candidate):
                    assert order[i].count(v)==1
                    s=json.loads((run/f'{v}-{mode}-{i}.json').read_text())
                    assert s['statements']==163777 and not s['failures']
                    elapsed=s['elapsedMs']
                    assert len(elapsed)==8662 and elapsed[-1]==s['totalMs']
                    assert all(t>=p for t,p in zip(elapsed, [0]+elapsed))
                    times.append(s['totalMs'])
                samples.append(times)
        report('current' if tags[0][0]=='currentmember' else 'all',base,candidate,mode,samples)
        if candidate=='member' and len(samples)==24:
            report('initial',base,candidate,mode,samples[:12])
            report('confirmation',base,candidate,mode,samples[12:])

print('set base candidate mode blocks wins min median max (% reduction of two-pass totals)')
check('member','raw',[('member',6),('member-reverse',6),('member-confirm',12)])
check('identstack','json',[('identstack',8)],('head','stack','identjson'))
check('idscan','raw',[('idscan',10),('idscan-back',10)])
check('sourcebound','json',[('sourcebound',6)])
check('keymembers','raw',[('keymembers',8)],('head','member','edges'))
check('member','raw',[('currentmember',16)])
