from statistics import median
import collections
d=collections.defaultdict(lambda:collections.defaultdict(list))
for l in open('runs/reexport.log'):
 name,mode,n,i,t=l.split()
 d[(mode,n)][name].append(float(t))
for k,rows in d.items():
 a,b=rows['head'],rows["indexed"]
 print(*k,*(round(x,4) for x in [median(a),median(b),100*(1-median(b)/median(a)),100*median([1-y/x for x,y in zip(a,b)])]),sum(y<x for x,y in zip(a,b)))
