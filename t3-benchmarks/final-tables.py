"""Generate the matched fresh-process tables for the final report."""
import json
from pathlib import Path
from statistics import median,quantiles
import sys

names={'head':'Upstream main','npm':'npm 0.162.0','member':'Member reader','indentwords':'Indentation scanner','memberindent':'Scanner + member reader','tokenmain':'Main with tokens','tokenarray':'Token array','tokenmemberonly':'Member reader','tokenmembers':'Array + member reader','identstack':'Guarded JSON stack'}
groups={
 'finalstandard':(['npm','head','indentwords','member','memberindent'],20,'head','raw'),
 'finalcount':(['tokenmain','tokenarray','tokenmemberonly','tokenmembers'],8,'tokenmain','raw'),
 'finalwalk':(['tokenmembers','tokenmemberonly','tokenarray','tokenmain'],8,'tokenmain','raw'),
 'finaljson':(['head','identstack'],6,'head','json')
}
def summarize(tag):
    versions,n,base,mode=groups[tag]
    run=Path('runs')/tag
    if tag=='finaljson':
        n=len(list(run.glob('head-json-*.json')))
        assert n>=4 and n%2==0
    samples={}
    for name in versions:
        times=[]
        for i in range(n):
            data=json.loads((run/f'{name}-{mode}-{i}.json').read_bytes())
            assert len(data['elapsedMs'])==8662 and data['statements']==163777 and not data['failures']
            if tag in ('finalcount','finalwalk'):assert data['tokens']==15285009
            if tag=='finalwalk':assert data['checksum']==2075848451804
            times.append(data['totalMs'])
        samples[name]=times
    def stats(control,v):
        a,b=samples[control],samples[v]
        paired=[100*(1-y/x) for x,y in zip(a,b)]
        q1,med,q3=quantiles(paired,n=4,method='inclusive')
        blocks=[100*(1-(b[i]+b[i+1])/(a[i]+a[i+1])) for i in range(0,n,2)]
        return dict(controlMedian=median(a),median=median(b),ratio=100*(1-median(b)/median(a)),paired=med,q1=q1,q3=q3,wins=sum(x>0 for x in paired),pairs=n,blockMedian=median(blocks),blockWins=sum(x>0 for x in blocks),blocks=n//2)
    matrix={v:{u:stats(u,v) for u in versions} for v in versions}
    Path(f'evidence/{tag}-matrix.json').write_text(json.dumps(matrix,indent=2)+'\n')
    rows=['| Version | Median, ms | Paired reduction vs main | Middle half | Wins |','| --- | ---: | ---: | ---: | ---: |']
    for name in sorted(versions,key=lambda k:median(samples[k])):
        cur=matrix[name][base]
        rest='— | — | —' if name==base else "{paired:.2f}% | {q1:.2f}% to {q3:.2f}% | {wins}/{pairs}".format(**cur)
        rows.append(f'| {names[name]} | {median(samples[name]):,.2f} | {rest} |')
    result='\n'.join(rows).replace(' -',' −').replace('−--','---')+'\n'
    Path(f'evidence/{tag}-table.md').write_text(result)
    print(tag)
    print(result)
    if len(versions)>=4:
        v='memberindent' if tag=='finalstandard' else 'tokenmembers'
        for u in versions:
            if u!=v:print(v,'vs',u,'{paired:.2f}% {wins}/{pairs}, blocks {blockMedian:.2f}% {blockWins}/{blocks}'.format(**matrix[v][u]))
for tag in sys.argv[1:]:summarize(tag)
