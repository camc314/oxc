#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
test ! -e builds/extjson
test ! -e runs/extjson
export CARGO_TARGET_DIR=/workspace/oxc/target CARGO_NET_OFFLINE=true CARGO_BUILD_JOBS=3
(cd extjson
 bash ../force-rebuild.sh
 cargo fmt -p oxc_parser_napi -- --check >../evidence/extjson-fmt.log 2>&1
 cargo clippy --locked -p oxc_parser_napi --all-features --all-targets >../evidence/extjson-clippy.log 2>&1
 cargo check --locked -p oxc_parser_napi >../evidence/extjson-default.log 2>&1
 cargo build --release --locked -p oxc_parser_napi --features allocator,external-json >../evidence/extjson-build.log 2>&1
 git diff --check)
bash snapshot.sh extjson
git -C extjson rev-parse HEAD >builds/extjson/revision
(cd bench
 node check.mjs extjson json >../runs/extjson-json.sha
 diff ../runs/{head,extjson}-json.sha
 node json-check.mjs head extjson >../evidence/extjson-json.log
 node --expose-gc external-check.mjs extjson >../evidence/extjson-retention.log
 for tag in head extjson extjson head;do node --expose-gc errors-only.mjs "$tag" >> ../evidence/extjson-errors-only.log;done
 node unicode-check.mjs head extjson > ../evidence/extjson-unicode.log
 node --expose-gc getter.mjs 4 head extjson >../runs/batch-getter-extjson.log
 node --expose-gc getter.mjs 4 extjson head >../runs/batch-getter-extjson-back.log)
RSS_LOG=/workspace/evidence/extjson-rss.log NODE_OPTIONS="--import=/workspace/bench/record-rss.mjs" python3 compare.py extjson 6 json head extjson >runs/extjson-ab.log
