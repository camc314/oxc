#!/bin/bash
cd /workspace
set -euo pipefail
. ./env.sh
export CARGO_TARGET_DIR=/workspace/oxc/target CARGO_NET_OFFLINE=true CARGO_BUILD_JOBS=3
cd extjson
bash ../force-rebuild.sh
cargo fmt --check -p oxc_parser_napi >../evidence/extjson-final-fmt.log 2>&1
cargo clippy --locked -p oxc_parser_napi --all-targets --all-features >../evidence/extjson-final-clippy.log 2>&1
