#!/bin/bash
# Build a named Node release for the fresh-process harness, using the checked
# out code for both JS and native parts. Linux GNU x86-64 as in this study.
set -euo pipefail
cd /workspace
work=${1:?pass an Oxc worktree path}
label=${2:?pass a new build label}
features=${3:-allocator}
[[ "$label" =~ ^[a-zA-Z0-9_-]+$ ]] || exit 2
root=$(git -C "$work" rev-parse --show-toplevel)
test -f "$root/napi/parser/Cargo.toml"
git -C "$root" diff --quiet HEAD -- || { echo 'Use a clean committed worktree';exit 2; }
test ! -e "builds/$label" || { echo "Build label already exists";exit 2; }
test "$(uname -sm)" = 'Linux x86_64'
mkdir -p builds evidence
target=/workspace/replay-targets/"$label"
test ! -e "$target"
(cd "$root"
 CARGO_TARGET_DIR="$target" cargo build --locked --release -p oxc_parser_napi --features "$features") > "evidence/$label-release.log" 2>&1
mkdir "builds/$label"
git -C "$root" archive HEAD:napi/parser src-js package.json | tar -xf - -C "builds/$label"
cp "$target/release/liboxc_parser_napi.so" "builds/$label/src-js/parser.linux-x64-gnu.node"
git -C "$root" rev-parse HEAD >"builds/$label/revision"
sha256sum "builds/$label/src-js/parser.linux-x64-gnu.node"
