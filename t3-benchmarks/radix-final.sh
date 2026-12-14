#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
bash native-trial.sh radixlimit radix raw,json 6
(
 cd bench
 node --expose-gc radix.mjs head radixlimit > ../runs/radixlimit-numbers.log 2>../evidence/radixlimit-check.log
 node --expose-gc radix.mjs radixlimit head > ../runs/radixlimit-reverse.log 2>../evidence/radixlimit-reverse.log
 node literals.mjs head radixlimit >../evidence/radixlimit-literals.log
)
bash parser-validation.sh radixlimit radix
