#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
test ! -e runs/asciiprefix
test ! -e runs/asciiprefix-reverse
diff runs/{head,asciiprefix}-raw.sha
test -s evidence/asciiprefix-edge.log
for tag in asciiprefix asciiprefix-reverse; do
 if [[ "$tag" = asciiprefix ]]; then pair=(head asciiprefix);else pair=(asciiprefix head);fi
 (cd bench; node --expose-gc prefix-decode.mjs "${pair[@]}" > ../runs/"$tag"-focused.log)
 (cd bench; node --expose-gc decode.mjs 6 "${pair[@]}" > ../runs/batch-decode-"$tag".log)
 python3 compare.py "$tag" 6 raw "${pair[@]}" >runs/"$tag"-ab.log
done
cat runs/asciiprefix{,-reverse}-focused.log >runs/asciiprefix-pooled.log
python3 focused-stats.py runs/asciiprefix-pooled.log >evidence/asciiprefix-focused.log
python3 pool.py asciiprefix asciiprefix asciiprefix-reverse >evidence/asciiprefix-pooled.log
python3 paired-spread.py raw head asciiprefix asciiprefix asciiprefix-reverse >>evidence/asciiprefix-pooled.log
