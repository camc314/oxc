#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
tag=$1
work=$2
export CARGO_NET_OFFLINE=true CARGO_BUILD_JOBS=3
test ! -e "runs/rust-$tag.log"
(cd "$work"; bash ../force-rebuild.sh)
sed -E "s@\.\./[a-zA-Z0-9_-]+/crates/@../$work/crates/@g" rustbench/Cargo.toml >scratch/tag-rust
cp scratch/tag-rust rustbench/Cargo.toml
cargo build --manifest-path rustbench/Cargo.toml --release > evidence/"$tag"-rust-build.log 2>&1
cp rustbench/target/release/t3rust rustbench/"$tag"
for name in head "$tag" "$tag" head head "$tag" "$tag" head;do
 rustbench/"$name" | sed "s/^/$name /"
done | tee runs/rust-"$tag".log
bash native-trial.sh "$tag" "$work" raw 10
case "$tag" in
 longlists) suite=lists;;
 quoted|quoted64|simdquotes) suite=strings;;
 *) exit 0;;
esac
cd bench
node --expose-gc parser-cases.mjs "$suite" head "$tag" > ../runs/"$tag"-focused.log 2>../evidence/"$tag"-edge.log
node --expose-gc parser-cases.mjs "$suite" "$tag" head > ../runs/"$tag"-back.log 2>../evidence/"$tag"-back-edge.log
