#!/bin/bash
set -eu -o pipefail
cd /workspace
. ./env.sh
test ! -e runs/batch-decode-late-1.log
(cd bench
 node --expose-gc prefix-subset.mjs 8 head asciiprefix > ../runs/batch-decode-late-1.log
 node --expose-gc prefix-subset.mjs 8 asciiprefix head > ../runs/batch-decode-late-2.log)
python3 pool.py asciiprefix late-1 late-2 |tee evidence/asciiprefix-subset.log
