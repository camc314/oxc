#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
tag=asciiprefix
test ! -e builds/"$tag"
cd nullwords
export CARGO_NET_OFFLINE=true CARGO_TARGET_DIR=/workspace/oxc/target CARGO_BUILD_JOBS=3
touch -c tasks/ast_tools/src/generators/raw_transfer.rs
cargo run -p oxc_ast_tools -- --quiet >../evidence/"$tag"-generation.log 2>&1
git diff --stat
git diff --check
cd ..
bash js-snapshot.sh "$tag" nullwords
git -C nullwords rev-parse HEAD >builds/"$tag"/revision
(cd bench; node prefix-check.mjs head "$tag" > ../evidence/"$tag"-edge.log)
(cd bench; node check.mjs "$tag" raw >../runs/"$tag"-raw.sha; diff ../runs/head-raw.sha ../runs/"$tag"-raw.sha)
