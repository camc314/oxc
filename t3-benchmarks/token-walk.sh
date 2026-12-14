#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
test ! -d runs/walk-normal
test ! -d runs/walk-reverse
export EXPECTED_TOKENS=15285009
export OXC_PASS=bench/token-walk.mjs
python3 compare.py walk-normal 4 raw tokenmain tokenarray >runs/walk-normal.log
python3 compare.py walk-reverse 4 raw tokenarray tokenmain >runs/walk-reverse.log
python3 - <<'PY' > evidence/token-walk.log
from pathlib import Path
import json
records=[json.loads(p.read_text()) for p in Path('runs').glob('walk-*/*.json')]
assert len(records)==16 and all(d['tokens']==15285009 and not d['failures'] for d in records)
checksums={d['checksum'] for d in records}
assert len(checksums)==1 and min(checksums)>0
print(len(records), 'passes, one checksum',checksums.pop())
PY
BASE=tokenmain python3 pool.py tokenarray walk-normal walk-reverse >> evidence/token-walk.log
python3 paired-spread.py raw tokenmain tokenarray walk-normal walk-reverse >> evidence/token-walk.log
