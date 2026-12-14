#!/bin/bash
# Run from workspace. Stack has both serializer changes, spans is the parent.
set -euo pipefail
cd /workspace
. ./env.sh
export CARGO_BUILD_JOBS=3 CARGO_NET_OFFLINE=true
test ! -e runs/estree-stack.log
(cd jsonstack; bash ../force-rebuild.sh)
bash serializer-trial.sh stack jsonstack
for name in spans stack stack spans spans stack stack spans;do
 estbench/"$name" | sed "s/^/$name /"
done | tee runs/estree-stack-parent.log
bash native-trial.sh stack jsonstack json 0
(
 cd bench
 node json-check.mjs head stack >../evidence/stack-json.log
 node literals.mjs head stack >../evidence/stack-literals.log
 node --expose-gc binding.mjs 8 spans stack >../runs/batch-binding-stack-parent.log
)
ROTATE=1 python3 compare.py stack 6 json head spans stack >runs/stack-ab.log
cd jsonstack
export CARGO_TARGET_DIR=/workspace/oxc/target
for f in typescript test262 estree-conformance babel; do test -e "tasks/coverage/$f" || ln -s "/workspace/oxc/tasks/coverage/$f" tasks/coverage/; done
cargo fmt -p oxc_estree -p oxc_ast_tools -- --check > ../evidence/stack-fmt.log 2>&1
cargo coverage estree > ../evidence/stack-coverage.log 2>&1
git status --short
