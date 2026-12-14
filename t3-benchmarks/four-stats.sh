#!/bin/bash
set -euo pipefail
cd /workspace
if [[ "$1" = jsonexports ]];then
 parents=(head stack nativeexports)
 tags=(jsonexports-back jsonexports-cross)
 mode=json
else
 test "$1" = rawmix
 parents=(head sharedids combined)
 tags=(rawmix rawmix-cross)
 mode=raw
fi
for b in "${parents[@]}"; do
 echo "Control $b"
 BASE=$b python3 pool.py "$1" "${tags[@]}"
 BASE=$b python3 paired-results.py "$1"|grep " $1 $mode "
 python3 paired-spread.py "$mode" "$b" "$1" "$1"
done
