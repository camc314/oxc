#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
export CARGO_NET_OFFLINE=true CARGO_BUILD_JOBS=2
test ! -e builds/identguard
(cd lower && bash ../force-rebuild.sh)
# Independent targets, no timed work in progress.
(
 export CARGO_TARGET_DIR=/workspace/estbench/target
test -n "$(grep '/lower/' estbench/Cargo.toml)"
cargo build --manifest-path estbench/Cargo.toml --release >evidence/identguard-standalone.log 2>&1
cp estbench/target/release/t3estree estbench/identguard
) &
standalone=$!
(cd lower
 export CARGO_TARGET_DIR=/workspace/oxc/target
 cargo build --locked --release -p oxc_parser_napi --features allocator >../evidence/identguard-build.log 2>&1)
bash snapshot.sh identguard
git -C lower rev-parse HEAD >builds/identguard/revision
wait "$standalone"
for bin in estbench/ident{json,guard} builds/ident{json,guard}/src-js/parser.linux-x64-gnu.node;do
 objcopy -O binary --only-section=.text "$bin" scratch/ident-guard-text
 echo "$(sha256sum scratch/ident-guard-text | cut -d' ' -f1) $bin"
done >evidence/identguard-text.log
cat evidence/identguard-text.log
(cd bench
 node json-check.mjs head identguard >../evidence/identguard-json.log
 node check.mjs identguard json >../runs/identguard-json.sha
 diff ../runs/{head,identguard}-json.sha
 node literals.mjs head identguard >../evidence/identguard-literals.log)
