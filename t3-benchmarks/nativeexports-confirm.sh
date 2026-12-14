set -eu -o pipefail
cd /workspace
. ./env.sh
test ! -e runs/nativeexports-repeat
(cd bench; node --expose-gc binding.mjs 8 nativeexports head >../runs/batch-binding-nativeexports-repeat.log)
python3 compare.py nativeexports-repeat 6 json nativeexports head >runs/nativeexports-repeat.log
