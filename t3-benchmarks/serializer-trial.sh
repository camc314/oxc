set -euo pipefail
cd /workspace
. ./env.sh
tag=$1
work=$2
export CARGO_BUILD_JOBS=3 CARGO_NET_OFFLINE=true
test ! -e "runs/estree-$tag.log" || exit 2
(
cd "$work"
export CARGO_TARGET_DIR=/workspace/oxc/target
cargo test -p oxc_estree --all-features --locked >../evidence/"$tag"-test.log 2>&1
cargo clippy -p oxc_estree --all-features --all-targets --locked >../evidence/"$tag"-clippy.log 2>&1
if [ "${3:-}" = gen ];then
 touch -c tasks/ast_tools/src/derives/estree.rs
 cargo run -p oxc_ast_tools -- --quiet > ../evidence/"$tag"-generation.log 2>&1
fi
git diff --stat
git diff --check
)
sed -E "s@\.\./[a-zA-Z0-9_-]+/crates/@../$work/crates/@g" estbench/Cargo.toml >scratch/tag-cargo
cp scratch/tag-cargo estbench/Cargo.toml
cargo build --manifest-path estbench/Cargo.toml --release >evidence/"$tag"-standalone.log 2>&1
cp estbench/target/release/t3estree "estbench/$tag"
for name in vectors "$tag" "$tag" vectors vectors "$tag" "$tag" vectors;do
 estbench/"$name" | sed "s/^/$name /"
done | tee runs/estree-"$tag".log
