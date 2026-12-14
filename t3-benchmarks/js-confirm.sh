#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
tag=$1
test ! -e "runs/$tag-reverse" || exit 2
cd bench
node --expose-gc decode.mjs "${PASSES:-12}" "$tag" head > ../runs/batch-decode-"$tag"-reverse.log
node --expose-gc batch.mjs raw "${PASSES:-12}" "$tag" head > ../runs/batch-raw-"$tag"-reverse.log
cd ..
python3 compare.py "$tag"-reverse "${FRESH:-10}" raw "$tag" head >runs/"$tag"-reverse.log
