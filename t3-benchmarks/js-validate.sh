#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
tag=$1
dir=$2
export CARGO_NET_OFFLINE=true CARGO_TARGET_DIR=/workspace/oxc/target CARGO_BUILD_JOBS=3
cd "$dir"
cargo fmt --check -p oxc_ast_tools >../evidence/"$tag"-fmt.log 2>&1
touch -c tasks/ast_tools/src/generators/raw_transfer.rs
cargo clippy --locked -p oxc_ast_tools --all-targets --all-features >../evidence/"$tag"-clippy.log 2>&1
cargo test --locked -p oxc_ast_tools >../evidence/"$tag"-tools-test.log 2>&1
cp ../experiments/vectors-coverage.node napi/parser/src-js/parser.linux-x64-gnu.node
cd napi/parser
RUN_RAW_TESTS=1 RUN_LAZY_TESTS=1 RUN_RAW_RANGE_TESTS=1 RUN_RAW_TOKENS_TESTS=1 ../../node_modules/.bin/vitest --dir ./test run --maxWorkers 2 --testTimeout 60000 >../../../evidence/"$tag"-test.log 2>&1
