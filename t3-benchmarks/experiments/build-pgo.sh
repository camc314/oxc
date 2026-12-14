#!/usr/bin/env bash
# Build a Linux x64 GNU parser binding with profile-guided optimization.
# Requires Node, Git, and 'rustup component add llvm-tools'.
set -euo pipefail
cd "$(dirname "$0")/../../.."
target=x86_64-unknown-linux-gnu
profdata="$(rustc --print sysroot)/lib/rustlib/$target/bin/llvm-profdata"
if [[ ! -x "$profdata" ]]; then
  echo "Install llvm-tools for the pinned Rust toolchain" >&2
  exit 1
fi
out="${CARGO_TARGET_DIR:-target}/$target/release"
profiles=$(mktemp -d)
trap 'rm -rf "$profiles"' EXIT
build() {
  # Explicit target keeps instrumentation out of build scripts and proc macros.
  RUSTFLAGS="-C linker-features=-lld -C $1" cargo build --locked --release \
    --target "$target" -p oxc_parser_napi --features allocator
}
build "profile-generate=$profiles"
cp "$out/liboxc_parser_napi.so" "$profiles/training.node"
git ls-files -z "*.js" "*.jsx" "*.ts" "*.tsx" > "$profiles/files"
export TRAIN_FILES="$profiles/files"
export LLVM_PROFILE_FILE="$profiles/%m.profraw"
NAPI_RS_NATIVE_LIBRARY_PATH="$profiles/training.node" node --input-type=module <<'JS'
import { readFileSync, lstatSync } from "node:fs";
import { parseSync } from "./napi/parser/src-js/index.js";

// Train on tracked sources only. Parse inputs as data, including malformed fixtures.
const files = readFileSync(process.env.TRAIN_FILES, "utf8").split("\0").filter(path => path && lstatSync(path).isFile());
for (const path of files) {
  const text = readFileSync(path, "utf8");
  for (const rawTransfer of [false, true]) parseSync(path, text, { rawTransfer }).program;
}
console.log("Trained both transfer paths on", files.length, "files");
JS
"$profdata" merge -o "$profiles/merged.profdata" "$profiles"/*.profraw
build "profile-use=$profiles/merged.profdata"
cp "$out/liboxc_parser_napi.so" "$out/parser.linux-x64-gnu.node"
echo "Optimized binding: $out/parser.linux-x64-gnu.node"
