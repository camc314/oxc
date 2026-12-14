#!/bin/bash
# Isolated build directories prevent Cargo reusing a library from another worktree.
set -euo pipefail
cd /workspace
kind=${1:?rust or estree}
base=${2:?upstream checkout path}
candidate=${3:?candidate checkout path}
tag=${4:?unused output name}
[[ $tag =~ ^[a-zA-Z0-9_-]+$ ]]
case "$kind" in
 rust) dir=rustbench; exe=t3rust;;
 estree) dir=estbench; exe=t3estree;;
 *) exit 2;;
esac
out="/workspace/replay-stages/$tag"
mkdir -p /workspace/replay-stages
mkdir "$out"
for name in head trial;do
 if [[ $name == head ]];then work=$base;else work=$candidate;fi
 root=$(git -C "$work" rev-parse --show-toplevel)
 git -C "$root" diff --quiet HEAD --
 git -C "$root" rev-parse HEAD > "$out/$name-revision"
 folder="$out/$name"
 mkdir -p "$folder/src"
 cp "$dir/src/main.rs" "$folder/src/"
 cp "$dir/Cargo.lock" "$folder/"
 python3 - "$dir" "$root" "$folder" <<'PY'
from pathlib import Path
import re,sys
src,checkout,out=map(Path,sys.argv[1:])
assert (checkout/'crates/oxc_parser').is_dir()
s=(src/'Cargo.toml').read_text()
s,n=re.subn(r'\.\./[\w-]+/crates/',lambda m:str(checkout/'crates')+'/',s)
assert n==s.count('{path=') and n>=3
(out/'Cargo.toml').write_text(s)
PY
 if [[ ${CHECK_ONLY:-0} == 1 ]];then
   cargo metadata --manifest-path "$folder/Cargo.toml" --locked --no-deps --format-version=1 > "$folder/metadata.json"
 else
   CARGO_TARGET_DIR="$folder/target" cargo build --release --locked --manifest-path "$folder/Cargo.toml"
 fi
done
if [[ ${CHECK_ONLY:-0} == 1 ]];then exit 0;fi
for name in head trial trial head head trial trial head trial head head trial trial head head trial;do
 "$out/$name/target/release/$exe" | sed "s/^/$name /"
done | tee "$out/raw.log"
python3 - "$kind" "$out/raw.log" <<'PY' |tee "$out/summary.txt"
from collections import defaultdict
from statistics import median
import sys
kind,log=sys.argv[1:]
series=defaultdict(list)
for s in open(log):
 fields=s.split()
 if kind=='rust':
  v,t,n=fields
  assert int(n)==163773
  mode='parse'
 else:
  v,mode,t,n=fields
  assert n=={'false':'1251033389','true':'1498854290'}[mode]
 series[mode,v].append(float(t))
for mode in sorted(set(k[0] for k in series)):
 a,b=series[mode,'head'],series[mode,'trial']
 assert len(a)==len(b)==(32 if kind=='rust' else 24)
 print(mode, 'passes',len(a),'medians ms',round(median(a),3),round(median(b),3),'paired reduction %',round(100*median(1-y/x for x,y in zip(a,b)),3),'wins',sum(y<x for x,y in zip(a,b)))
PY
