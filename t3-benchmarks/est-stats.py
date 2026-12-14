from statistics import median
from collections import defaultdict
import sys
for path in sys.argv[1:] or ['runs/estree.log']:
 d=defaultdict(list)
 for line in open(path):
  if len(line.split())!=4:continue
  v,r,t,n=line.split()
  d[r,n,v].append(float(t))
 for r,n in sorted(set(k[:2] for k in d)):
  keys=[v for x,y,v in d if (x,y)==(r,n)]
  if len(keys)!=2:continue
  a,b=(d[r,n,v] for v in keys)
  print(path,r,n,keys,len(a),len(b),*[round(x,2) for x in (median(a),median(b),100*(1-median(b)/median(a)),100*median(1-y/x for x,y in zip(a,b)))],sum(y<x for x,y in zip(a,b)))
