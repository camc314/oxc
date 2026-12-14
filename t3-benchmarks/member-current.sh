#!/bin/bash
set -eu
cd /workspace
. ./env.sh
test ! -e runs/currentmember
cmp builds/{head,member}/src-js/parser.linux-x64-gnu.node
diff -qr --exclude='*.node' nofix/napi/parser/src-js builds/member/src-js
diff -u <(sed 's/experimentalRawTransfer: raw/rawTransfer: raw/' bench/bench/local-parsers.mjs) bench/bench/current-parsers.mjs
diff -u <(sed 's/local-parsers/current-parsers/' bench/bench/local-pass.mjs) bench/bench/current-pass.mjs
OXC_PASS=bench/current-pass.mjs python3 compare.py currentmember 16 raw head member >runs/currentmember.log
python3 pool.py member currentmember >evidence/currentmember-fresh.log
python3 paired-spread.py raw head member currentmember >>evidence/currentmember-fresh.log
python3 file-latency.py raw head member currentmember >evidence/currentmember-latency.log
(cd bench
 node --expose-gc decode.mjs 8 member head >../runs/batch-decode-currentmember.log
 node --expose-gc decode.mjs 8 head member >../runs/batch-decode-currentmember-back.log)
python3 pool.py member currentmember currentmember-back >evidence/currentmember-stats.log
python3 pool.py member member member-reverse currentmember currentmember-back |grep decode >evidence/currentmember-pooled-decode.log
