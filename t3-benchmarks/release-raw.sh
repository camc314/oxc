#!/bin/bash
# After release-smoke.sh has installed the exact release binary and fixtures.
set -euo pipefail
cd /workspace
. ./env.sh
work=$1
tag=$2
cmp "$work"/napi/parser/src-js/parser.linux-x64-gnu.node builds/"$tag"/src-js/parser.linux-x64-gnu.node
cd "$work"/napi/parser
RUN_RAW_TESTS=1 RUN_LAZY_TESTS=1 RUN_RAW_RANGE_TESTS=1 ../../node_modules/.bin/vitest run test/parse-raw.test.ts --maxWorkers 1 --testTimeout 60000 >../../../evidence/"$tag"-release-raw.log 2>&1
