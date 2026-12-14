#!/bin/bash
set -euo pipefail
. /workspace/env.sh
cd /workspace/"$1"
export CARGO_NET_OFFLINE=true CARGO_TARGET_DIR=/workspace/oxc/target CARGO_BUILD_JOBS=3
for f in typescript test262 estree-conformance babel; do test -e "tasks/coverage/$f" || ln -s "/workspace/oxc/tasks/coverage/$f" tasks/coverage/; done
test -e node_modules || ln -s /workspace/test-tools/node_modules node_modules
mkdir -p target
if [[ "$1" != vectors ]]; then cp ../vectors/target/{checker.ts,App.tsx,RadixUIAdoptionSection.jsx,pdf.mjs,antd.js} target/; fi
bash ../force-rebuild.sh
cargo clippy --locked -p oxc_parser_napi --all-features --all-targets >../evidence/"$2"-clippy.log 2>&1
cargo build --locked --profile coverage -p oxc_parser_napi --features tokens >../evidence/"$2"-coverage-build.log 2>&1
cp /workspace/oxc/target/coverage/liboxc_parser_napi.so napi/parser/src-js/parser.linux-x64-gnu.node
cd napi/parser
RUN_RAW_TESTS=1 RUN_LAZY_TESTS=1 RUN_RAW_RANGE_TESTS=1 RUN_RAW_TOKENS_TESTS=1 ../../node_modules/.bin/vitest --dir ./test run --maxWorkers 2 --testTimeout 60000 > ../../../evidence/"$2"-test.log 2>&1
