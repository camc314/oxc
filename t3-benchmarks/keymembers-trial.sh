#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
test ! -e runs/keymembers
test ! -e builds/keymembers
git -C keymembers diff --check
diff -qr --exclude='*.node' builds/{head,edges}/src-js
diff -qr --exclude='*.node' keymembers/napi/parser/src-js builds/member/src-js
cmp builds/{head,member}/src-js/parser.linux-x64-gnu.node
cp -r builds/member builds/keymembers
cp builds/edges/src-js/parser.linux-x64-gnu.node builds/keymembers/src-js/
sha256sum builds/{head,member,edges,keymembers}/src-js/*.node >evidence/keymembers-hashes.log
(cd bench
 node check.mjs keymembers raw > ../runs/keymembers-raw.sha
 diff ../runs/{head,keymembers}-raw.sha
 node ids-check.mjs head keymembers >../evidence/keymembers-ids.log
 node dispatch-check.mjs head keymembers >../evidence/keymembers-dispatch.log
 node --expose-gc batch.mjs raw 4 head member edges keymembers >../runs/batch-raw-keymembers.log
 node --expose-gc batch.mjs raw 4 member head keymembers edges >../runs/batch-raw-keymembers-cross.log)
ROTATE=1 python3 compare.py keymembers 8 raw head member edges keymembers >runs/keymembers.log
for b in head member edges; do echo "$b"; BASE="$b" python3 pool.py keymembers keymembers keymembers-cross; done >evidence/keymembers-stats.log
