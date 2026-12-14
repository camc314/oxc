set -eu
. ./env.sh
export CARGO_NET_OFFLINE=true
for pair in 'vectors head' 'oxc edges'; do
 read dir name <<< "$pair"
 cat > rustbench/Cargo.toml <<TOML
[package]
name="t3rust"
version="0.1.0"
edition="2024"
[profile.release]
panic="abort"
lto="fat"
codegen-units=1
[dependencies]
oxc_allocator={path="../$dir/crates/oxc_allocator"}
oxc_parser={path="../$dir/crates/oxc_parser"}
oxc_span={path="../$dir/crates/oxc_span"}
TOML
 cargo build --manifest-path rustbench/Cargo.toml --release
 cp rustbench/target/release/t3rust rustbench/"$name"
done
for name in head edges edges head head edges edges head; do
 rustbench/"$name" | sed "s/^/$name /"
done | tee runs/rust-only.log
