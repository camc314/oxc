#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
work=$1
tag=$2
flags=$3
cd "$work"
export CARGO_TARGET_DIR=/workspace/oxc/target CARGO_BUILD_JOBS=3 CARGO_NET_OFFLINE=true
for f in typescript test262 babel estree-conformance;do test -e tasks/coverage/$f || ln -s /workspace/oxc/tasks/coverage/$f tasks/coverage/;done
test -e node_modules || ln -s /workspace/test-tools/node_modules node_modules
mkdir -p target
cp ../vectors/target/{checker.ts,App.tsx,RadixUIAdoptionSection.jsx,pdf.mjs,antd.js} target/
bash ../force-rebuild.sh
cargo fmt -p oxc_parser_napi -- --check > ../evidence/"$tag"-api-fmt.log 2>&1
cargo clippy --locked -p oxc_parser_napi --all-targets --all-features > ../evidence/"$tag"-api-clippy.log 2>&1
cargo build --locked -p oxc_parser_napi --profile coverage --features "$flags" >../evidence/"$tag"-coverage-build.log 2>&1
cp ../oxc/target/coverage/liboxc_parser_napi.so napi/parser/src-js/parser.linux-x64-gnu.node
cd napi/parser
RUN_RAW_TESTS=1 RUN_LAZY_TESTS=1 RUN_RAW_RANGE_TESTS=1 RUN_RAW_TOKENS_TESTS=1 ../../node_modules/.bin/vitest --dir ./test run --maxWorkers 2 --testTimeout 60000 >../../../evidence/"$tag"-api-test.log 2>&1
