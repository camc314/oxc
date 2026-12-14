from statistics import median
import sys, collections
for path in sys.argv[1:]:
 rows=collections.defaultdict(list)
 for line in open(path):
  key,t,count=line.split()
  assert count=='163773'
  rows[key].append(float(t))
 a=rows.pop('head')
 for v,b in rows.items():
  assert len(a)==len(b)
  print(path,v,len(b),*[round(x,3) for x in (median(a),median(b),100*(1-median(b)/median(a)),100*median(1-y/x for x,y in zip(a,b)))],sum(y<x for x,y in zip(a,b)))
