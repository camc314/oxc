#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
export CARGO_NET_OFFLINE=true CARGO_BUILD_JOBS=3
for dir in vectors spans; do
 cat >estbench/Cargo.toml <<TOML
[package]
name="t3estree"
version="0.1.0"
edition="2024"
[profile.release]
panic="abort"
lto="fat"
codegen-units=1
[dependencies]
oxc_allocator={path="../$dir/crates/oxc_allocator"}
oxc_ast_visit={path="../$dir/crates/oxc_ast_visit",features=["serialize"]}
oxc_parser={path="../$dir/crates/oxc_parser"}
oxc_span={path="../$dir/crates/oxc_span"}
TOML
 cargo build --manifest-path estbench/Cargo.toml --release
 cp estbench/target/release/t3estree estbench/"$dir"
done
for name in vectors spans spans vectors vectors spans spans vectors; do
 estbench/"$name" | sed "s/^/$name /"
done | tee runs/estree.log
