#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
test ! -e runs/estree-identjson.log
test -e lower/node_modules || ln -s /workspace/test-tools/node_modules lower/node_modules
(cd lower
 export CARGO_TARGET_DIR=/workspace/oxc/target CARGO_NET_OFFLINE=true CARGO_BUILD_JOBS=3
 bash ../force-rebuild.sh
 cargo fmt -p oxc_estree -p oxc_ast_tools -- --check
)
bash serializer-trial.sh identjson lower gen
bash native-trial.sh identjson lower json 0
(cd bench
 node json-check.mjs head identjson > ../evidence/identjson-json.log
 node literals.mjs head identjson >../evidence/identjson-literals.log
 node --expose-gc binding.mjs 6 identjson head >../runs/batch-binding-identjson-back.log
 node --expose-gc identifier-json.mjs head identjson > ../runs/identjson-focused.log 2> ../evidence/identjson-probes.log
 node --expose-gc identifier-json.mjs identjson head > ../runs/identjson-back.log 2> ../evidence/identjson-back-probes.log
)
cat runs/identjson-{focused,back}.log >runs/identjson-pooled.log
python3 compare.py identjson 8 json head identjson >runs/identjson-ab.log
