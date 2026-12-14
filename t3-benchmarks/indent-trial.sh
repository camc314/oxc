#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
bash rust-trial.sh indentwords indentwords
(cd bench
 node indent-edges.mjs head indentwords >../evidence/indentwords-edges.log
 node check.mjs indentwords json >../runs/indentwords-json.sha
 diff ../runs/{head,indentwords}-json.sha
 node --expose-gc parser-cases.mjs indentation head indentwords > ../runs/indentwords-focus.log 2>../evidence/indentwords-1.log
 node --expose-gc parser-cases.mjs indentation indentwords head > ../runs/indentwords-reverse.log 2>../evidence/indentwords-2.log
 node --expose-gc batch.mjs native 16 indentwords head >../runs/batch-native-indentwords-back.log)
python3 compare.py indentwords-back 10 raw indentwords head >runs/indentwords-back.log
for name in indentwords head head indentwords indentwords head head indentwords;do
 rustbench/"$name" | sed "s/^/$name /"
done >runs/rust-indentwords-back.log
cat runs/rust-indentwords{,-back}.log >runs/rust-indentwords-pooled.log
cat runs/indentwords-{focus,reverse}.log >runs/indentwords-pooled.log
python3 focused-stats.py runs/indentwords-pooled.log > evidence/indentwords-focus.log
python3 rust-summary.py runs/rust-indentwords{,-back,-pooled}.log > evidence/indentwords-stats.log
python3 pool.py indentwords indentwords indentwords-back >>evidence/indentwords-stats.log
python3 paired-spread.py raw head indentwords indentwords indentwords-back >>evidence/indentwords-stats.log
