from pathlib import Path
import json,statistics as st
def summary(tag,x,y):
 a,b=st.median(x),st.median(y)
 print(tag, f'{a:.2f} -> {b:.2f} MiB, {len(x)} pairs, change {100*(b/a-1):+.2f}%')
def read(path):
 return [json.loads(line) for line in Path(path).read_text().splitlines()]
rows=read('evidence/extjson-errors-only.log')
for phase in ['pass-1','pass-2','after-gc']:
 for k in ('peakKiB','rss'):
  scale=1024 if k=='peakKiB' else 1024**2
  summary(phase+' '+k,*[[r[k]/scale for r in rows if r['name']==v and r['stage']==phase] for v in ['head','extjson']])
p=Path('evidence/extjson-rss.log')
if p.is_file():
 rows=read(p)
 summary('fresh peak',*[[r['maxRSSKiB']/1024 for r in rows if Path(r['file']).name.startswith(v+'-')] for v in ['head','extjson']])
