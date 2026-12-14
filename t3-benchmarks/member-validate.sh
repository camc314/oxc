#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
bash js-tools-validate.sh member nofix
(cd nofix
 export CARGO_NET_OFFLINE=true CARGO_BUILD_JOBS=3 CARGO_TARGET_DIR=/workspace/oxc/target
 git diff --name-only -- apps/oxlint/src-js/generated napi/parser/src-js/generated | xargs sha256sum >../evidence/member-before.sha
 cargo run --locked -p oxc_ast_tools -- --quiet >../evidence/member-repeat.log 2>&1
 sha256sum -c ../evidence/member-before.sha >../evidence/member-regen.log
 git diff --check)
diff -qr --exclude='*.node' nofix/napi/parser/src-js builds/member/src-js
