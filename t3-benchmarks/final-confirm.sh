#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
unset OXC NODE_OPTIONS ROTATE
test ! -e runs/finalconfirm
cmp builds/{tokenmain,tokenmembers}/src-js/parser.linux-x64-gnu.node
export OXC_PASS=bench/token-pass.mjs EXPECTED_TOKENS=15285009
python3 compare.py finalconfirm 8 raw tokenmembers tokenmain >runs/finalconfirm.log
BASE=tokenmain python3 pool.py tokenmembers finalconfirm >evidence/finalconfirm-stats.log
BASE=tokenmain python3 pool.py tokenmembers finalcount finalconfirm >>evidence/finalconfirm-stats.log
python3 paired-spread.py raw tokenmain tokenmembers finalcount finalconfirm >>evidence/finalconfirm-stats.log
