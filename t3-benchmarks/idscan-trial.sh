#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
bash idscan-mask.sh
bash rust-trial.sh idscan idscan
(cd bench
 node idscan-edges.mjs head idscan >../evidence/idscan-edges.log
 node check.mjs idscan json >../runs/idscan-json.sha
 diff ../runs/{head,idscan}-json.sha
 node --expose-gc parser-cases.mjs identifiers head idscan > ../runs/idscan-focus.log 2>../evidence/idscan-1.log
 node --expose-gc parser-cases.mjs identifiers idscan head > ../runs/idscan-reverse.log 2>../evidence/idscan-2.log
 node --expose-gc batch.mjs native 16 idscan head >../runs/batch-native-idscan-back.log)
python3 compare.py idscan-back 10 raw idscan head >runs/idscan-back.log
for name in idscan head head idscan idscan head head idscan;do
 rustbench/"$name" | sed "s/^/$name /"
done >runs/rust-idscan-back.log
cat runs/rust-idscan{,-back}.log >runs/rust-idscan-pooled.log
cat runs/idscan-{focus,reverse}.log >runs/idscan-pooled.log
python3 focused-stats.py runs/idscan-pooled.log > evidence/idscan-focus.log
python3 rust-summary.py runs/rust-idscan{,-back,-pooled}.log > evidence/idscan-stats.log
python3 pool.py idscan idscan idscan-back >>evidence/idscan-stats.log
python3 paired-spread.py raw head idscan idscan idscan-back >>evidence/idscan-stats.log
