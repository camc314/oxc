#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
test ! -e runs/rawmix
test ! -e builds/rawmix
git -C rawmix diff --check
diff -qr --exclude='*.node' combined/napi/parser/src-js builds/combined/src-js
diff -qr rawmix/napi/parser/src-js/generated builds/sharedids/src-js/generated
cmp rawmix/napi/parser/src-js/raw-transfer/common.js builds/combined/src-js/raw-transfer/common.js
cmp builds/{edges,combined}/src-js/parser.linux-x64-gnu.node
cp -r builds/combined builds/rawmix
cp -r rawmix/napi/parser/src-js/generated builds/rawmix/src-js/
diff -qr --exclude='*.node' rawmix/napi/parser/src-js builds/rawmix/src-js
sha256sum builds/{head,sharedids,combined,rawmix}/src-js/*.node >evidence/rawmix-hashes.log
(cd bench
 node check.mjs rawmix raw > ../runs/rawmix-raw.sha
 diff ../runs/{head,rawmix}-raw.sha
 node ids-check.mjs head rawmix >../evidence/rawmix-ids.log
 node dispatch-check.mjs head rawmix >../evidence/rawmix-dispatch.log
 node --expose-gc batch.mjs raw 6 head sharedids combined rawmix >../runs/batch-raw-rawmix.log
 node --expose-gc batch.mjs raw 6 sharedids head rawmix combined >../runs/batch-raw-rawmix-cross.log)
ROTATE=1 python3 compare.py rawmix 8 raw head sharedids combined rawmix >runs/rawmix.log
