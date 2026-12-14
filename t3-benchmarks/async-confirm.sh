#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
test ! -e runs/fifo-reverse.log
cd bench
for mode in t3 32768;do
 for i in {0..7};do
  variants=(fifo head)
  if (( i%2 ));then variants=(head fifo);fi
  for v in "${variants[@]}";do
   ROUND=$i node --expose-gc async-fifo.mjs "$v" "$mode"
  done
 done
done >../runs/fifo-reverse.log
cd ..
cat runs/fifo{,-reverse}.log >runs/fifo-pooled.log
for tag in fifo-reverse fifo-pooled;do
 python3 focused-stats.py <(cut -d' ' -f1-5 runs/"$tag".log) >evidence/"$tag"-stats.log
done
