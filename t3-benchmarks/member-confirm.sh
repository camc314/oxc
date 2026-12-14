#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
test ! -e runs/member-confirm
cmp builds/{head,member}/src-js/parser.linux-x64-gnu.node
diff -qr --exclude='*.node' nofix/napi/parser/src-js builds/member/src-js
RSS_LOG=/workspace/evidence/member-rss.log NODE_OPTIONS='--import=/workspace/bench/record-rss.mjs' python3 compare.py member-confirm 12 raw member head >runs/member-confirm.log
python3 pool.py member member-confirm >evidence/member-confirm.log
python3 pool.py member member member-reverse member-confirm >evidence/member-pooled.log
python3 paired-spread.py raw head member member member-reverse member-confirm >>evidence/member-pooled.log
python3 file-latency.py raw head member member member-reverse member-confirm >evidence/member-latency.log
python3 - <<'PY' >>evidence/member-confirm.log
import json,statistics as st
from pathlib import Path
rows=[json.loads(s) for s in open('evidence/member-rss.log')]
for v in ['head','member']:
 x=[r['maxRSSKiB']/1024 for r in rows if Path(r['file']).name.startswith(v+'-')]
 assert len(x)==12
 print(v,'peak RSS, MiB',round(st.median(x),2))
PY
bash member-focus.sh
