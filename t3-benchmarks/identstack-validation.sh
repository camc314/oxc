#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
export CARGO_TARGET_DIR=/workspace/oxc/target CARGO_BUILD_JOBS=3 CARGO_NET_OFFLINE=true
cd identstack
for f in typescript test262 babel estree-conformance;do test -e tasks/coverage/$f || ln -s /workspace/oxc/tasks/coverage/$f tasks/coverage/;done
bash ../force-rebuild.sh
touch -c tasks/ast_tools/src/derives/estree.rs
cargo fmt -p oxc_estree -p oxc_ast_tools -- --check >../evidence/identstack-fmt.log 2>&1
cargo clippy --locked -p oxc_estree --all-features --all-targets >../evidence/identstack-clippy-final.log 2>&1
cargo clippy --locked -p oxc_ast_tools --all-features --all-targets >../evidence/identstack-tools-clippy.log 2>&1
cargo test --locked -p oxc_estree --all-features >../evidence/identstack-estree-final.log 2>&1
cargo test --locked -p oxc_ast_tools >../evidence/identstack-tools-test.log 2>&1
cargo test --locked -p oxc_ast --all-features >../evidence/identstack-ast-test.log 2>&1
sha256sum crates/oxc_ast/src/generated/derive_estree.rs > ../evidence/identstack-source.sha
cargo run --locked -p oxc_ast_tools -- --quiet >../evidence/identstack-regenerate.log 2>&1
sha256sum -c ../evidence/identstack-source.sha
cargo coverage estree > ../evidence/identstack-coverage.log 2>&1
git diff --check
git status --short
