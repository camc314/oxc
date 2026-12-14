"""Quantiles of differences between consecutive completion timestamps, per fresh process."""
import json,sys,statistics as st
from pathlib import Path
mode,base,trial,*tags=sys.argv[1:]
samples=[]
def metrics(p):
 d=json.loads(p.read_text())
 ts=d['elapsedMs']
 assert len(ts)==8662 and not d['failures'] and d['statements']==163777
 assert d['totalMs']==ts[-1]
 elapsed=[b-a for a,b in zip([0,*ts[:-1]],ts,strict=True)]
 assert min(elapsed)>=0
 q=st.quantiles(elapsed,n=100,method='inclusive')
 return (q[49],q[94],q[98],max(elapsed),ts[-1])
for tag in tags:
 folder=Path('runs')/tag
 n=len(list(folder.glob(f'{base}-{mode}-*.json')))
 assert n>0 and n==len(list(folder.glob(f'{trial}-{mode}-*.json')))
 for i in range(n):
  samples.append([metrics(folder/f'{v}-{mode}-{i}.json') for v in (base,trial)])
for i,metric in enumerate(['p50','p95','p99','maximum','total']):
 a,b=zip(*[(x[i],y[i]) for x,y in samples])
 print(mode,base,trial,len(a),metric,*[round(x,6) for x in [st.median(a),st.median(b),100*st.median(1-y/x for x,y in zip(a,b))]],sum(y<x for x,y in zip(a,b)))
