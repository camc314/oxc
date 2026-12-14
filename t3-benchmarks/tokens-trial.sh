#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
test ! -d builds/tokenmain
test ! -d builds/tokenarray
test ! -d runs/tokenarray
export CARGO_BUILD_JOBS=3 CARGO_NET_OFFLINE=true CARGO_TARGET_DIR=/workspace/oxc/target
(
 cd pristine
 bash ../force-rebuild.sh
 touch -c crates/oxc_str/src/lib.rs
 cargo build --release -p oxc_parser_napi --locked --features allocator,tokens > ../evidence/tokenmain-build.log 2>&1
)
for v in tokenmain tokenarray;do
 bash snapshot.sh "$v"
 d=builds/"$v"/src-js/raw-transfer
 if [[ $v == tokenarray ]];then
  cp slice/napi/parser/src-js/raw-transfer/eager.js "$d"/
  git -C slice rev-parse HEAD >builds/"$v"/revision
 else
  git -C pristine rev-parse HEAD >builds/"$v"/revision
 fi
 cp "$d"/eager.js "$d"/token-probe.js
 echo 'export {deserializeTokens};' >>"$d"/token-probe.js
done
cmp builds/{tokenmain,tokenarray}/src-js/parser.linux-x64-gnu.node
sha256sum builds/{tokenmain,tokenarray}/src-js/*.node >evidence/tokenmain-hashes.log
(cd bench; node token-check.mjs tokenmain tokenarray >../evidence/tokenarray-check.log)
export EXPECTED_TOKENS=$(python3 -c 'import json;print(json.load(open("evidence/tokenarray-check.log"))["tokens"])')
export OXC_PASS=bench/token-pass.mjs
for direction in normal reverse; do
 if [[ $direction == normal ]];then
   pair=(tokenmain tokenarray)
 else
   pair=(tokenarray tokenmain)
 fi
 (cd bench; node --expose-gc token-decode.mjs 12 "$EXPECTED_TOKENS" "${pair[@]}" >../runs/batch-tokens-"$direction".log)
 python3 compare.py tokenarray-"$direction" 8 raw "${pair[@]}" > runs/tokenarray-"$direction".log
done
