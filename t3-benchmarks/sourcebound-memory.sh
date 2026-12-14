#!/bin/bash
set -eu
cd /workspace/bench
node sourcebound-memory.mjs census >../evidence/sourcebound-census.log
for n in 16384 65536 65537;do
 for v in head sourcebound sourcebound head head sourcebound sourcebound head;do
  UV_THREADPOOL_SIZE=1 timeout 15 node --expose-gc sourcebound-memory.mjs "$v" "$n"
 done
done >../runs/sourcebound-queue.log
cd ..
python3 - <<'PY' >evidence/sourcebound-memory.log
import json,statistics as st
from pathlib import Path
rows=[json.loads(l) for l in open('runs/sourcebound-queue.log')]
for n in [16384,65536,65537]:
 for v in ['head','sourcebound']:
  x=[r for r in rows if r['name']==v and r['n']==n]
  assert len(x)==4
  print(n,v,'queue delta MiB (RSS, virtual)',*(round(st.median(r[k] for r in x)/1024,2) for k in ['rssKiB','virtualKiB']))
rows=[json.loads(l) for l in open('evidence/sourcebound-rss.log')]
for v in ['head','sourcebound']:
 x=[r['maxRSSKiB']/1024 for r in rows if Path(r['file']).name.startswith(v+'-')]
 assert len(x)==6
 print(v,'fresh maxRSS MiB',round(st.median(x),2))
PY
