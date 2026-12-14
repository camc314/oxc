from pathlib import Path
from statistics import median
from collections import defaultdict
d=defaultdict(list)
sums=set()
for line in Path('runs/keyword-variants.log').read_text().splitlines():
 label,elapsed,checksum,index,count=line.split()
 sums.add(checksum)
 assert len(d[label])==int(index)
 assert count=='6963499'
 d[label].append(float(elapsed))
assert len(sums)==1 and all(len(g)==20 for g in d.values())
for ref in ['original','edges']:
 a=d[ref]
 for name,b in d.items():
  if ref!=name:
   print(ref,name,len(a),*(round(x,3) for x in [median(a),median(b),100*(1-median(b)/median(a)),100*median(1-y/x for x,y in zip(a,b))]),sum(y<x for x,y in zip(a,b)))
