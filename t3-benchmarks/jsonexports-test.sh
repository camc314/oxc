#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
bash native-trial.sh jsonexports jsonexports json 0
(cd bench
 node json-check.mjs head jsonexports > ../evidence/jsonexports-json.log
 node literals.mjs head jsonexports >../evidence/jsonexports-literals.log
 node --expose-gc nativeexports.mjs stack jsonexports >../runs/jsonexports-focus.log 2>../evidence/jsonexports-check.log
 node --expose-gc nativeexports.mjs jsonexports stack >../runs/jsonexports-back.log 2>../evidence/jsonexports-check-back.log
 node --expose-gc binding.mjs 6 jsonexports stack nativeexports head >../runs/batch-binding-jsonexports-back.log
 node --expose-gc binding.mjs 6 nativeexports head jsonexports stack >../runs/batch-binding-jsonexports-cross.log
)
ROTATE=1 python3 compare.py jsonexports 8 json head stack nativeexports jsonexports >runs/jsonexports.log
