set -euo pipefail
cd /workspace
. ./env.sh
export CARGO_NET_OFFLINE=true CARGO_BUILD_JOBS=3 CARGO_TARGET_DIR=/workspace/oxc/target
cd encoding
for f in typescript test262 estree-conformance babel; do test -e "tasks/coverage/$f" || ln -s "/workspace/oxc/tasks/coverage/$f" tasks/coverage/; done
bash ../force-rebuild.sh
cargo fmt -p oxc_estree -p oxc_ast_tools -- --check >../evidence/typed-fmt.log 2>&1
cargo clippy --locked -p oxc_estree --all-targets --all-features > ../evidence/typed-clippy-final.log 2>&1
cargo clippy --locked -p oxc_ast_tools --all-targets --all-features >../evidence/typed-tools-clippy.log 2>&1
cargo test --locked -p oxc_estree --all-features >../evidence/typed-test-final.log 2>&1
cargo test --locked -p oxc_ast_tools >../evidence/typed-tools-test.log 2>&1
cargo test --locked -p oxc_ast --all-features > ../evidence/typed-ast-test.log 2>&1
cargo build --release --locked -p oxc_parser_napi --features allocator >../evidence/typed-build-final.log 2>&1
sha256sum ../builds/typed/src-js/*.node ../oxc/target/release/liboxc_parser_napi.so > ../evidence/typed-hash.log
cargo coverage estree >../evidence/typed-coverage.log 2>&1
git status --short
