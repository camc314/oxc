import statistics as st
from collections import defaultdict
for suffix,base in [('', 'vectors'),('-parent','stack')]:
 m=defaultdict(list)
 for s in open('runs/estree-identstack'+suffix+'.log'):
  v,r,t,n=s.split()
  assert n=={'false':'1251033389','true':'1498854290'}[r]
  m[v,r].append(float(t))
 for r in ['false','true']:
  a,b=m[base,r],m['identstack',r]
  assert len(a)==len(b)==12
  print(base,r,len(a),*[round(x,3) for x in (st.median(a),st.median(b),100*(1-st.median(b)/st.median(a)),100*st.median(1-y/x for x,y in zip(a,b)))],sum(y<x for x,y in zip(a,b)))
