set -eu -o pipefail
cd /workspace
. ./env.sh
tag=$1
work=$2
test ! -e "runs/$tag" && test ! -e "builds/$tag" || exit 2
cd "$work"
export CARGO_NET_OFFLINE=true CARGO_TARGET_DIR=/workspace/oxc/target CARGO_BUILD_JOBS=3
touch -c tasks/ast_tools/src/generators/raw_transfer.rs
cargo run -p oxc_ast_tools -- --quiet > ../evidence/"$tag"-generation.log 2>&1
git diff --stat
git diff --check
cd ..
bash js-snapshot.sh "$tag" "$work"
git -C "$work" rev-parse HEAD >"builds/$tag/revision"
cd bench
node check.mjs "$tag" raw >../runs/"$tag"-raw.sha
diff ../runs/head-raw.sha ../runs/"$tag"-raw.sha
node --expose-gc decode.mjs "${PASSES:-12}" head "$tag" > ../runs/batch-decode-"$tag".log
node --expose-gc batch.mjs raw "${PASSES:-12}" head "$tag" > ../runs/batch-raw-"$tag".log
cd ..
python3 compare.py "$tag" "${FRESH:-10}" raw head "$tag" >runs/"$tag"-ab.log
