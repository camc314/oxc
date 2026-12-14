#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
export FRESH=6 PASSES=8
bash generator-trial.sh member nofix
(cd bench; node dispatch-check.mjs head member >../evidence/member-check.log; node ids-check.mjs head member >../evidence/member-ids.log)
bash js-confirm.sh member
python3 pool.py member member member-reverse > evidence/member-stats.log
