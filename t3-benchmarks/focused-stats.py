from statistics import median
import collections,sys,os
for path in sys.argv[1:]:
 d=collections.defaultdict(lambda:collections.defaultdict(list))
 for l in open(path):
  name,mode,n,i,t=l.split()
  d[(mode,n)][name].append(float(t))
 for k,rows in d.items():
  a=rows.pop(os.getenv("BASE","head"))
  name,b=next(iter(rows.items()))
  assert len(a)==len(b)
  print(name,*k,len(a),*(round(x,5) for x in [median(a),median(b),100*(1-median(b)/median(a)),100*median([1-y/x for x,y in zip(a,b)])]),sum(y<x for x,y in zip(a,b)))
