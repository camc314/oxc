#!/bin/bash
# Requires a new worktree at /workspace/identstack on perf/compact-json-stack,
# with ../experiments/identstack-prototype.patch applied. Regenerates derive_estree.
set -euo pipefail
cd /workspace
. ./env.sh
test ! -e runs/estree-identstack.log
test ! -e builds/identstack
test "$(git -C identstack rev-parse HEAD)" = "$(git -C oxc rev-parse perf/compact-json-stack)"
(cd identstack
 test -e node_modules || ln -s /workspace/test-tools/node_modules node_modules
 bash ../force-rebuild.sh
 grep -q try_serialize_identifier tasks/ast_tools/src/derives/estree.rs
 cargo fmt -p oxc_estree -p oxc_ast_tools)
bash serializer-trial.sh identstack identstack gen
test "$(grep -c try_serialize_identifier identstack/crates/oxc_ast/src/generated/derive_estree.rs)" = 4
for v in identstack stack stack identstack stack identstack identstack stack;do
 estbench/"$v" | sed "s/^/$v /"
done >runs/estree-identstack-parent.log
bash native-trial.sh identstack identstack json 0
(cd bench
 node json-check.mjs head identstack >../evidence/identstack-json.log
 node literals.mjs head identstack >../evidence/identstack-literals.log
 node --expose-gc identifier-json.mjs stack identstack >../runs/identstack-focus.log 2>../evidence/identstack-probes.log
 node --expose-gc identifier-json.mjs identstack stack >>../runs/identstack-focus.log 2>>../evidence/identstack-probes.log
 node --expose-gc binding.mjs 6 identstack stack identjson head >../runs/batch-binding-identstack-back.log
 node --expose-gc binding.mjs 6 identjson head identstack stack >../runs/batch-binding-identstack-cross.log)
BASE=stack python3 focused-stats.py runs/identstack-focus.log >evidence/identstack-focus.log
ROTATE=1 python3 compare.py identstack 8 json head stack identjson identstack >runs/identstack.log
for b in head stack identjson;do
 echo "Control $b"
 BASE=$b python3 pool.py identstack identstack-back identstack-cross
 BASE=$b python3 paired-results.py identstack|grep " identstack json "
 python3 paired-spread.py json "$b" identstack identstack
done >evidence/identstack-stats.log
