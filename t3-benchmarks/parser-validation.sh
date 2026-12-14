set -euo pipefail
cd /workspace
. ./env.sh
export CARGO_NET_OFFLINE=true CARGO_BUILD_JOBS=3 CARGO_TARGET_DIR=/workspace/oxc/target
tag=$1
cd "$2"
for f in typescript test262 estree-conformance babel; do test -e "tasks/coverage/$f" || ln -s "/workspace/oxc/tasks/coverage/$f" tasks/coverage/; done
bash ../force-rebuild.sh
cargo fmt -p oxc_parser -- --check > ../evidence/"$tag"-fmt.log 2>&1
cargo test --locked -p oxc_parser > ../evidence/"$tag"-test.log 2>&1
cargo clippy --locked -p oxc_parser --all-targets --all-features > ../evidence/"$tag"-clippy.log 2>&1
cargo coverage parser > ../evidence/"$tag"-coverage.log 2>&1
git status --short
