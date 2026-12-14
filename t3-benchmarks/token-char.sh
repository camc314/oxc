set -euo pipefail
cd /workspace
. ./env.sh
test ! -e builds/tokenchar
bash snapshot.sh tokenchar /workspace/builds/tokenmain/src-js/parser.linux-x64-gnu.node
d=builds/tokenchar/src-js/raw-transfer
cp nofix/napi/parser/src-js/raw-transfer/eager.js "$d"/
git -C nofix rev-parse HEAD >builds/tokenchar/revision
cp "$d"/eager.js "$d"/token-probe.js
echo 'export {deserializeTokens};' >>"$d"/token-probe.js
cmp builds/{tokenmain,tokenchar}/src-js/parser.linux-x64-gnu.node
(cd bench; node token-check.mjs tokenmain tokenchar >../evidence/tokenchar-check.log)
cmp evidence/{tokenarray,tokenchar}-check.log
export EXPECTED_TOKENS=$(python3 -c 'import json;print(json.load(open("evidence/tokenchar-check.log"))["tokens"])')
export OXC_PASS=bench/token-pass.mjs
for direction in normal reverse;do
 if [[ $direction == normal ]]; then
  pair=(tokenarray tokenchar)
 else
  pair=(tokenchar tokenarray)
 fi
 (cd bench; node --expose-gc token-decode.mjs 12 "$EXPECTED_TOKENS" "${pair[@]}" >../runs/batch-tokens-char-"$direction".log)
done
ROTATE=1 python3 compare.py tokenchar 6 raw tokenmain tokenarray tokenchar >runs/tokenchar.log
