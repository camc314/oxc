import statistics as st,sys
for log in sys.argv[1:]:
 rows={}
 for line in open('runs/'+log+'.log'):
  a=line.split()
  if 'median' in a:continue
  name,t=a[3:5] if len(a)==5 else a[:2]
  rows.setdefault(name,[]).append(float(t))
 print(log)
 for k,v in rows.items():
  ref=next(iter(rows.values()))
  print(k,len(v),round(st.median(v),3),round((1-st.median(v)/st.median(ref))*100,2),round(st.median([(1-b/a)*100 for a,b in zip(ref,v)]),2),sum(x<y for x,y in zip(v,ref)))
