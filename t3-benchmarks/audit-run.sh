#!/bin/bash
set -euo pipefail
cd /workspace
for v in group indexed; do
 if ! cmp -s builds/"$v"/src-js/parser.linux-x64-gnu.node builds/"$v-clean"/src-js/parser.linux-x64-gnu.node; then
  cd bench
  for mode in raw json; do
   node check.mjs "$v-clean" "$mode" > ../runs/"$v-clean-$mode.sha"
   diff "../runs/head-$mode.sha" "../runs/$v-clean-$mode.sha"
  done
  if [ "$v" = group ]; then
   node --expose-gc imports.mjs head group-clean > ../runs/imports-clean.log
  else
   node --expose-gc reexport.mjs head indexed-clean >../runs/reexport-clean.log
   node --expose-gc batch.mjs native 10 head indexed-clean >../runs/batch-native-indexed-clean.log
  fi
  cd ..
 fi
done
python3 compare.py import-audit 6 raw,json head group-clean indexed-clean >runs/import-audit.log
