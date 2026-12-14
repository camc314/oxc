#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
bash rust-trial.sh simdquotes simdquotes
cat runs/simdquotes-{focused,back}.log >runs/simdquotes-pooled.log
(cd bench
 node quoted-check.mjs head simdquotes > ../evidence/simdquotes-random.log
 node check.mjs simdquotes json > ../runs/simdquotes-json.sha
 diff ../runs/{head,simdquotes}-json.sha
 node json-check.mjs head simdquotes >../evidence/simdquotes-json.log
 node --expose-gc batch.mjs native 16 simdquotes head >../runs/batch-native-simdquotes-repeat.log)
python3 compare.py simdquotes-repeat 10 raw simdquotes head >runs/simdquotes-repeat.log
python3 pool.py simdquotes simdquotes simdquotes-repeat >evidence/simdquotes-pooled.log
python3 rust-summary.py runs/rust-simdquotes.log >>evidence/simdquotes-pooled.log
python3 focused-stats.py runs/simdquotes-pooled.log >evidence/simdquotes-focus.log
