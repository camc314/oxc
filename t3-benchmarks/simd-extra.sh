#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
test ! -e runs/simd-versus-bulk.log
(cd bench
 node --expose-gc parser-cases.mjs strings quoted64 simdquotes >../runs/simd-versus-bulk.log 2>../evidence/simd-versus-bulk-edge.log
 node --expose-gc parser-cases.mjs strings simdquotes quoted64 >>../runs/simd-versus-bulk.log 2>>../evidence/simd-versus-bulk-edge.log)
BASE=quoted64 python3 focused-stats.py runs/simd-versus-bulk.log >evidence/simd-versus-bulk.log
for name in simdquotes head head simdquotes simdquotes head head simdquotes;do
 rustbench/"$name" | sed "s/^/$name /"
done >runs/rust-simdquotes-second.log
cat runs/rust-simdquotes{,-second}.log >runs/rust-simdquotes-pooled.log
python3 rust-summary.py runs/rust-simdquotes{,-second,-pooled}.log >evidence/simd-versus-baseline.log
