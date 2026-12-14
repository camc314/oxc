from pathlib import Path
from statistics import median
import sys, json, os
base=os.getenv("BASE","head")
variant,*tags=sys.argv[1:]
def results(label,rows):
 if not rows:return
 a,b=zip(*rows)
 print(variant,label,len(rows),*(round(x,3) for x in [median(a),median(b),100*(1-median(b)/median(a)),100*median(1-y/x for x,y in rows)]),sum(y<x for x,y in rows))
for mode in ['raw','json']:
 rows=[]
 for tag in tags:
  d=Path('runs')/tag
  for i in range(10000):
   paths=[d/f'{v}-{mode}-{i}.json' for v in [base,variant]]
   if not all(p.exists() for p in paths):break
   samples=[json.loads(p.read_text()) for p in paths]
   assert all(len(s['elapsedMs'])==8662 and s['statements']==163777 and not s['failures'] for s in samples)
   rows.append([s['totalMs'] for s in samples])
 results(mode,rows)
for mode in ['decode','raw','binding','native','tokens','getter']:
 for j in [1,2]:
  rows=[]
  for tag in tags:
   p=Path('runs')/f'batch-{mode}-{tag}.log'
   if not p.exists():continue
   pairs={}
   for l in p.read_text().splitlines():
    f=l.split()
    pairs.setdefault(f[3],{})[f[0]]=float(f[j])
   rows.extend((d[base],d[variant]) for d in pairs.values() if base in d and variant in d)
  results(f'{mode}-{["cpu","elapsed"][j-1]}',rows)
