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
