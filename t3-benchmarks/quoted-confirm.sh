#!/bin/bash
set -euo pipefail
cd /workspace
# Wait for any concurrent validation before starting timed passes.
mkdir -p scratch
exec 9>scratch/raw-validation.lock
flock 9
. ./env.sh
test ! -d runs/quoted64-repeat
test ! -f runs/batch-native-quoted64-repeat.log
(cd bench; node --expose-gc batch.mjs native 16 quoted64 head >../runs/batch-native-quoted64-repeat.log)
python3 compare.py quoted64-repeat 10 raw quoted64 head >runs/quoted64-repeat.log
python3 pool.py quoted64 quoted64 quoted64-repeat >evidence/quoted64-pooled.log
python3 paired-spread.py raw head quoted64 quoted64 quoted64-repeat >>evidence/quoted64-pooled.log
