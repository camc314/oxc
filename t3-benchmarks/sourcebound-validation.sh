#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
export CARGO_NET_OFFLINE=true CARGO_BUILD_JOBS=3 CARGO_TARGET_DIR=/workspace/oxc/target
cd sourcebound
bash ../force-rebuild.sh
cargo fmt --check -p oxc_napi -p oxc_parser_napi >../evidence/sourcebound-fmt.log 2>&1
for component in oxc_napi oxc_parser_napi;do
 cargo clippy --locked -p "$component" --all-features --all-targets > ../evidence/sourcebound-"$component"-clippy.log 2>&1
done
git diff --check
