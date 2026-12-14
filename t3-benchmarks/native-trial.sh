#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
export CARGO_TARGET_DIR=/workspace/oxc/target CARGO_NET_OFFLINE=true CARGO_BUILD_JOBS=3
tag=$1
work=$2
modes=$3
n=$4
test ! -e "builds/$tag" && test ! -e "runs/$tag" || exit 2
cd "$work"
bash ../force-rebuild.sh
cargo build --release --locked -p oxc_parser_napi --features allocator >../evidence/"$tag"-build.log 2>&1
git diff --check
cd ..
bash snapshot.sh "$tag"
git -C "$work" rev-parse HEAD >"builds/$tag/revision"
if cmp -s builds/{head,"$tag"}/src-js/parser.linux-x64-gnu.node;then echo duplicate binary;exit 3;fi
cd bench
for mode in ${modes//,/ };do
 node check.mjs "$tag" "$mode" > ../runs/"$tag"-"$mode".sha
 diff ../runs/head-"$mode".sha ../runs/"$tag"-"$mode".sha
done
if [[ $modes == *raw* ]];then
 node --expose-gc batch.mjs native 16 head "$tag" > ../runs/batch-native-"$tag".log
fi
if [[ $modes == *json* ]];then
 node --expose-gc binding.mjs 6 head "$tag" > ../runs/batch-binding-"$tag".log
fi
cd ..
if (( n == 0 )); then exit 0; fi
python3 compare.py "$tag" "$n" "$modes" head "$tag" > runs/"$tag"-ab.log
