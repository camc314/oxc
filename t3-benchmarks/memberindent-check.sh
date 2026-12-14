#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
test ! -e builds/memberindent
git -C memberindent diff --check
cmp memberindent/crates/oxc_parser/src/lexer/whitespace.rs indentwords/crates/oxc_parser/src/lexer/whitespace.rs
diff -qr --exclude='*.node' memberindent/napi/parser/src-js builds/member/src-js
cp -r builds/member builds/memberindent
cp builds/indentwords/src-js/parser.linux-x64-gnu.node builds/memberindent/src-js/
cmp builds/{indentwords,memberindent}/src-js/parser.linux-x64-gnu.node
sha256sum builds/{head,member,indentwords,memberindent}/src-js/*.node >evidence/memberindent-hashes.log
(cd bench
 node check.mjs memberindent raw >../runs/memberindent-raw.sha
 diff ../runs/{head,memberindent}-raw.sha
 node dispatch-check.mjs head memberindent >../evidence/memberindent-dispatch.log
 node ids-check.mjs head memberindent >../evidence/memberindent-ids.log
 node indent-edges.mjs head memberindent >../evidence/memberindent-edges.log)
bash release-smoke.sh memberindent memberindent
