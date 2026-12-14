#!/bin/bash
set -euo pipefail
cd /workspace/exports
. ../env.sh
export CARGO_NET_OFFLINE=true CARGO_TARGET_DIR=/workspace/oxc/target CARGO_BUILD_JOBS=3
bash ../force-rebuild.sh
cargo build --locked --release -p oxc_parser_napi --features allocator >../evidence/exports-build.log 2>&1
cd ..
bash snapshot.sh exports
git -C exports rev-parse HEAD >builds/exports/revision
cd bench
node --expose-gc exports.mjs head exports >../runs/exports.log
node check.mjs exports raw > ../runs/exports-raw.sha
diff ../runs/{head,exports}-raw.sha
node --expose-gc batch.mjs native 12 head exports >../runs/batch-native-exports.log
cd ..
python3 compare.py exports 8 raw head exports >runs/exports-ab.log
