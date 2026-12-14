#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
tag=$1
dir=$2
cd "$dir"
cp ../experiments/vectors-coverage.node napi/parser/src-js/parser.linux-x64-gnu.node
cd napi/parser
RUN_RAW_TESTS=1 RUN_LAZY_TESTS=1 RUN_RAW_RANGE_TESTS=1 RUN_RAW_TOKENS_TESTS=1 ../../node_modules/.bin/vitest --dir ./test run --maxWorkers 2 --testTimeout 60000 >../../../evidence/"$tag"-test.log 2>&1
