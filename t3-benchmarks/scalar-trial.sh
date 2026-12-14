#!/bin/bash
# Start from a clean main checkout at "lower" with the scalar prototype applied.
set -euo pipefail
cd /workspace
. ./env.sh
export CARGO_BUILD_JOBS=3 CARGO_NET_OFFLINE=true
(
 cd lower
 export CARGO_TARGET_DIR=/workspace/oxc/target
 bash ../force-rebuild.sh
 touch -c crates/oxc_str/src/lib.rs
 cargo fmt -p oxc_estree -p oxc_str -- --check >../evidence/scalar-fmt.log 2>&1
 cargo test -p oxc_str --locked --features serialize > ../evidence/scalar-str-test.log 2>&1
 cargo clippy -p oxc_str --all-targets --features serialize --locked > ../evidence/scalar-str-clippy.log 2>&1
)
bash serializer-trial.sh scalar lower
bash native-trial.sh scalar lower json 6
(cd bench; node json-check.mjs head scalar > ../evidence/scalar-json.log; node literals.mjs head scalar > ../evidence/scalar-literals.log)
