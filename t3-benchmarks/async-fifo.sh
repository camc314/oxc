#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
test ! -e builds/fifo
test ! -e runs/fifo.log
bash js-snapshot.sh fifo fifo
git -C fifo rev-parse HEAD >builds/fifo/revision
cd bench
core=$(python3 -c 'import os;print(max(os.sched_getaffinity(0)))')
for v in head fifo;do taskset -c "$core" node async-order.mjs "$v" >>../evidence/fifo-order.log;done
node check.mjs fifo raw >../runs/fifo-raw.sha
diff ../runs/{head,fifo}-raw.sha
node ids-check.mjs head fifo >../evidence/fifo-ids.log
for mode in t3 32768;do
 for i in {0..7};do
  variants=(head fifo)
  if (( i%2 ));then variants=(fifo head);fi
  for v in "${variants[@]}";do
   ROUND=$i node --expose-gc async-fifo.mjs "$v" "$mode"
  done
 done
done >../runs/fifo.log
cd ..
python3 focused-stats.py <(cut -d' ' -f1-5 runs/fifo.log) >evidence/fifo-stats.log
