#!/bin/bash
# JS-only variants must run against exactly the unmodified release binary.
set -eu
cd /workspace
bash snapshot.sh "$1" /workspace/builds/head/src-js/parser.linux-x64-gnu.node
cp -r "$2/napi/parser/src-js" builds/"$1"/
cp builds/head/src-js/parser.linux-x64-gnu.node builds/"$1"/src-js/
cmp builds/head/src-js/parser.linux-x64-gnu.node builds/"$1"/src-js/parser.linux-x64-gnu.node
