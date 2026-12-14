set -eu -o pipefail
cd /workspace
. ./env.sh
(
 cd nativeexports
 export CARGO_NET_OFFLINE=true CARGO_BUILD_JOBS=3 CARGO_TARGET_DIR=/workspace/oxc/target
 bash ../force-rebuild.sh
 cargo fmt -p oxc_parser_napi -- --check > ../evidence/nativeexports-fmt.log 2>&1
 cargo clippy --locked -p oxc_parser_napi --all-features --all-targets >../evidence/nativeexports-clippy.log 2>&1
)
bash native-trial.sh nativeexports nativeexports json 6
(cd bench
 node json-check.mjs head nativeexports >../evidence/nativeexports-json.log
 node --expose-gc nativeexports.mjs head nativeexports > ../runs/nativeexports-focused.log 2> ../evidence/nativeexports-check.log
 node --expose-gc nativeexports.mjs nativeexports head > ../runs/nativeexports-back.log 2> ../evidence/nativeexports-back-check.log
)
