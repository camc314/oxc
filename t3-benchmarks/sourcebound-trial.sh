#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
bash native-trial.sh sourcebound sourcebound json 0
(cd bench
 node json-check.mjs head sourcebound >../evidence/sourcebound-json.log
 node unicode-check.mjs head sourcebound >../evidence/sourcebound-unicode.log
 node --expose-gc sourcebound.mjs head sourcebound >../runs/sourcebound-focus.log 2>../evidence/sourcebound-1.log
 node --expose-gc sourcebound.mjs sourcebound head >../runs/sourcebound-reverse.log 2>../evidence/sourcebound-2.log
 node --expose-gc binding.mjs 6 sourcebound head >../runs/batch-binding-sourcebound-back.log)
cat runs/sourcebound-{focus,reverse}.log >runs/sourcebound-pooled.log
python3 focused-stats.py runs/sourcebound-pooled.log > evidence/sourcebound-focus.log
RSS_LOG=/workspace/evidence/sourcebound-rss.log NODE_OPTIONS="--import=/workspace/bench/record-rss.mjs" python3 compare.py sourcebound 6 json head sourcebound >runs/sourcebound.log
python3 pool.py sourcebound sourcebound sourcebound-back >evidence/sourcebound-stats.log
python3 paired-spread.py json head sourcebound sourcebound >>evidence/sourcebound-stats.log
