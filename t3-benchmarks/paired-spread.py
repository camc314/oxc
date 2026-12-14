"""Summarize paired fresh-process dispersion on original labels and tags."""
import json,statistics as st,sys
from pathlib import Path
def paired(mode,baseline,candidate,*tags):
 changes=[]
 for tag in tags:
  d=Path('runs')/tag
  a,b=[[json.loads(p.read_text()) for p in sorted(d.glob(f'{name}-{mode}-*.json'))] for name in [baseline,candidate]]
  assert a and len(a)==len(b),tag
  for x,y in zip(a,b,strict=True):
   assert all(t['statements']==163777 and len(t['elapsedMs'])==8662 and not t['failures'] for t in [x,y])
   if baseline.startswith('token'): assert x['tokens']==y['tokens']==15285009
   changes.append(100*(1-y['totalMs']/x['totalMs']))
 q=st.quantiles(changes,n=4,method='inclusive')
 print(candidate,baseline,mode,len(changes),sum(v>0 for v in changes),*[f'{x:.2f}' for x in [min(changes),*q,max(changes)]])
if len(sys.argv)>1:paired(*sys.argv[1:])
else:
 paired('raw','tokenmain','tokenarray','tokenarray-normal','tokenarray-reverse')
 paired('json','head','nativeexports','nativeexports','nativeexports-repeat')
 paired('json','head','stack','stack','stack-confirm')
 paired('raw','head','sharedids','sharedids','sharedids-reverse')
