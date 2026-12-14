#!/bin/bash
set -eu -o pipefail
cd /workspace
. ./env.sh
test ! -f runs/batch-tokens-walk-1.log
export CHECKSUM=2075848451804
(cd bench
 node --expose-gc token-walk-decode.mjs 6 15285009 tokenmain tokenarray >../runs/batch-tokens-walk-1.log
 node --expose-gc token-walk-decode.mjs 6 15285009 tokenarray tokenmain >../runs/batch-tokens-walk-2.log)
BASE=tokenmain python3 pool.py tokenarray walk-1 walk-2 >evidence/token-walk-decode.log
python3 - <<'PY' >>evidence/token-walk-decode.log
from statistics import median
from pathlib import Path
rows={'tokenmain':[],'tokenarray':[]}
for i in (1,2):
 for l in Path(f'runs/batch-tokens-walk-{i}.log').read_text().splitlines():
  v,cpu,wall,j,n,walk,value=l.split()
  rows[v].append(float(walk))
a,b=rows.values()
assert len(a)==len(b)==12
print('walk elapsed',median(a),median(b),100*median(1-y/x for x,y in zip(a,b)),sum(y<x for x,y in zip(a,b)))
PY
cat evidence/token-walk-decode.log
