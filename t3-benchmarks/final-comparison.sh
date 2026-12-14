#!/bin/bash
# The fresh runs are separate. Keep the ordinary and token-enabled libraries distinct.
set -euo pipefail
cd /workspace
. ./env.sh
unset OXC NODE_OPTIONS OXC_PASS EXPECTED_TOKENS
export ROTATE=1
case "${1:?choose standard, prepare, verify, count, walk, json or test}" in
 standard)
   test ! -e runs/finalstandard
   cmp builds/{head,member}/src-js/parser.linux-x64-gnu.node
   python3 compare.py finalstandard 20 raw npm head indentwords member memberindent >runs/finalstandard.log
   ;;
 prepare)
   test ! -e builds/tokenmembers
   test ! -e builds/tokenmemberonly
   git -C tokenmembers diff --check
   for label in tokenmembers tokenmemberonly;do
     cp -r builds/member builds/"$label"
     cp builds/tokenmain/src-js/parser.linux-x64-gnu.node builds/"$label"/src-js/
     cmp builds/{tokenarray,"$label"}/src-js/parser.linux-x64-gnu.node
   done
   cp tokenmembers/napi/parser/src-js/raw-transfer/eager.js builds/tokenmembers/src-js/raw-transfer/
   cmp builds/{tokenarray,tokenmembers}/src-js/raw-transfer/eager.js
   bash final-comparison.sh verify
   ;;
 verify)
   cmp builds/{tokenarray,tokenmembers}/src-js/raw-transfer/eager.js
   for label in tokenarray tokenmemberonly tokenmembers;do
     cmp builds/{tokenmain,"$label"}/src-js/parser.linux-x64-gnu.node
   done
   diff -qr --exclude='*.node' builds/tokenmembers/src-js tokenmembers/napi/parser/src-js
   diff -qr --exclude='*.node' builds/tokenmemberonly/src-js nofix/napi/parser/src-js
   sha256sum builds/{tokenmain,tokenarray,tokenmemberonly,tokenmembers}/src-js/*.node >evidence/tokenmembers-hashes.log
   (cd bench
     node final-token.mjs tokenmain tokenmembers >../evidence/tokenmembers-check.log
     cmp ../evidence/{tokenarray,tokenmembers}-check.log
     node check.mjs tokenmembers raw >../runs/tokenmembers-raw.sha
     diff ../runs/{head,tokenmembers}-raw.sha)
   ;;
 count|walk)
   trial="final$1"
   test ! -e "runs/$trial"
   export EXPECTED_TOKENS=15285009
   if [[ "$1" == count ]];then
     export OXC_PASS=bench/token-pass.mjs
     pair=(tokenmain tokenarray tokenmemberonly tokenmembers)
   else
     export OXC_PASS=bench/token-walk.mjs
     pair=(tokenmembers tokenmemberonly tokenarray tokenmain)
   fi
   python3 compare.py "$trial" 8 raw "${pair[@]}" >"runs/$trial.log"
   ;;
 json)
   test ! -e runs/finaljson
   ROTATE=0 python3 compare.py finaljson 6 json head identstack >runs/finaljson.log
   ;;
 test)
   bash release-smoke.sh tokenmembers tokenmembers
   bash js-vitest.sh tokenmembers tokenmembers
   ;;
esac
