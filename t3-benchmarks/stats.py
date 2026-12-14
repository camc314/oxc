import os,statistics as st,glob
base=os.getenv('BASE','head')
for path in glob.glob(os.getenv('LOGS','runs/batch*.log')):
 for j in [1,2]:
  rows={}
  for l in open(path):
   f=l.split()
   rows.setdefault(f[0],[]).append(float(f[j]))
  if len(rows)!=2 or base not in rows:continue
  a=rows.pop(base)
  b=next(iter(rows.values()))
  if len(a)!=len(b):continue
  print(path,j,len(a),*[round(x,2) for x in [st.median(a),st.median(b),100*(1-st.median(b)/st.median(a)),100*st.median([1-y/x for x,y in zip(a,b)])]],sum(y<x for x,y in zip(a,b)))
