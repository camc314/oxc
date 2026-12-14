#!/bin/bash
set -eu
cd /workspace
. ./env.sh
test ! -e runs/batch-raw-warmmember.log
cmp builds/{head,member}/src-js/parser.linux-x64-gnu.node
(cd bench
 node --expose-gc batch.mjs raw 8 member head >../runs/batch-raw-warmmember.log
 node --expose-gc batch.mjs raw 8 head member >../runs/batch-raw-warmmember-back.log)
python3 pool.py member warmmember warmmember-back >evidence/warmmember-stats.log
python3 pool.py member member member-reverse warmmember warmmember-back |grep 'raw-' >evidence/warmmember-pooled.log
