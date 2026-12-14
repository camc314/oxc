#!/bin/bash
# Pass the exact measured release binary to the public-API suites.
set -euo pipefail
cd /workspace
. ./env.sh
while (( $# ));do
 work=$1
 tag=$2
 shift 2
 (
 cd "$work"
 test -e node_modules || ln -s /workspace/test-tools/node_modules node_modules
 for f in typescript test262 babel estree-conformance;do test -e tasks/coverage/$f || ln -s /workspace/oxc/tasks/coverage/$f tasks/coverage/;done
 mkdir -p target
 cp ../vectors/target/{checker.ts,App.tsx,RadixUIAdoptionSection.jsx,pdf.mjs,antd.js} target/
 diff -qr --exclude='*.node' napi/parser/src-js ../builds/"$tag"/src-js
 file=napi/parser/src-js/parser.linux-x64-gnu.node
 test ! -f "$file" || cmp "$file" ../builds/"$tag"/src-js/parser.linux-x64-gnu.node
 cp ../builds/"$tag"/src-js/parser.linux-x64-gnu.node "$file"
 cd napi/parser
 ../../node_modules/.bin/vitest run test/parse.test.ts test/esm.test.ts test/visit.test.ts test/lazy-deserialization.test.ts test/wrap.test.js --maxWorkers 1 --testTimeout 60000 >../../../evidence/"$tag"-release-smoke.log 2>&1
 tail -5 ../../../evidence/"$tag"-release-smoke.log
 )
done
