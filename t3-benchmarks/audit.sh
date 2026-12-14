#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
export CARGO_TARGET_DIR=/workspace/oxc/target CARGO_NET_OFFLINE=true CARGO_BUILD_JOBS=3
audit_variant(){
 local dir=$1 name=$2
 (cd "$dir"; shift 2; if [ "$#" -eq 0 ]; then bash ../force-rebuild.sh; else touch -c "$@"; fi
 cargo build --release --locked -p oxc_parser_napi --features allocator) > "evidence/audit-$name.log" 2>&1
 bash snapshot.sh "$name-clean"
 git -C "$dir" rev-parse HEAD >"builds/$name-clean/revision"
 local binary=src-js/parser.linux-x64-gnu.node
 sha256sum "builds/$name/$binary" "builds/$name-clean/$binary"
 if cmp -s "builds/$name/$binary" "builds/$name-clean/$binary"; then echo "$name matches"; else echo "$name differs"; fi
}
audit_variant pristine head
audit_variant oxc group napi/parser/src/lib.rs
audit_variant reexport indexed napi/parser/src/lib.rs crates/oxc_parser/src/lib.rs
