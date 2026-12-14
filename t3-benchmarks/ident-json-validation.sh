#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
export CARGO_TARGET_DIR=/workspace/oxc/target CARGO_BUILD_JOBS=3 CARGO_NET_OFFLINE=true
cd lower
for f in typescript test262 babel estree-conformance;do test -e tasks/coverage/$f || ln -s /workspace/oxc/tasks/coverage/$f tasks/coverage/;done
bash ../force-rebuild.sh
touch -c tasks/ast_tools/src/derives/estree.rs
cargo fmt -p oxc_estree -p oxc_ast_tools -- --check >../evidence/identjson-fmt.log 2>&1
cargo clippy --locked -p oxc_estree --all-features --all-targets >../evidence/identjson-clippy-final.log 2>&1
cargo clippy --locked -p oxc_ast_tools --all-features --all-targets >../evidence/identjson-tools-clippy.log 2>&1
cargo test --locked -p oxc_estree --all-features >../evidence/identjson-estree-final.log 2>&1
cargo test --locked -p oxc_ast_tools >../evidence/identjson-tools-test.log 2>&1
cargo test --locked -p oxc_ast --all-features >../evidence/identjson-ast-test.log 2>&1
sha256sum crates/oxc_ast/src/generated/derive_estree.rs > ../evidence/identjson-source.sha
cargo run --locked -p oxc_ast_tools -- --quiet >../evidence/identjson-regenerate.log 2>&1
sha256sum -c ../evidence/identjson-source.sha
cargo coverage estree > ../evidence/identjson-coverage.log 2>&1
git diff --check
git status --short
