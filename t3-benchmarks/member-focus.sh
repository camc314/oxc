#!/bin/bash
cd /workspace
set -euo pipefail
. ./env.sh
test ! -e runs/member-focused.log
(cd bench
 node --expose-gc member-decode.mjs head member >../runs/member-focused.log
 node --expose-gc member-decode.mjs member head >>../runs/member-focused.log)
python3 focused-stats.py runs/member-focused.log >evidence/member-focused.log
