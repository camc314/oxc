#!/bin/bash
set -eu
cd /workspace
mkdir -p builds/"$1"
cp -r oxc/napi/parser/src-js builds/"$1"/
cp oxc/napi/parser/package.json builds/"$1"/
cp "${2:-oxc/target/release/liboxc_parser_napi.so}" builds/"$1"/src-js/parser.linux-x64-gnu.node
git -C oxc rev-parse HEAD > builds/"$1"/revision
