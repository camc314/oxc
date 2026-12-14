import os,sys,json,statistics as st,pathlib
base=os.getenv("BASE","head")
for tag in sys.argv[1:]:
 paths=pathlib.Path('runs')/tag
 for mode in ['raw','json']:
  variants=sorted({p.name.split('-'+mode+'-')[0] for p in paths.glob('*-'+mode+'-*.json')})
  for v in variants:
   if v==base: continue
   a=[]; b=[]
   for i in range(1000):
    pair=[paths/f'{x}-{mode}-{i}.json' for x in [base,v]]
    if not all(p.exists() for p in pair): break
    for row,p in zip((a,b),pair):
     d=json.load(open(p))
     assert len(d['elapsedMs'])==8662 and d['statements']==163777 and not d['failures']
     row.append(d['totalMs'])
   if a: print(tag,v,mode,len(a),*(round(x,2) for x in [st.median(a),st.median(b),100*(1-st.median(b)/st.median(a)),100*st.median(1-y/x for x,y in zip(a,b))]),sum(y<x for x,y in zip(a,b)))
