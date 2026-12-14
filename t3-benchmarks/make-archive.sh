#!/bin/bash
set -euo pipefail
cd /workspace
mapfile -t refs < <(python3 - <<'PY'
import ast
node=next(n for n in ast.parse(open("package.py").read()).body if isinstance(n,ast.For))
for name in ast.literal_eval(node.iter): print('perf/'+name)
PY
)
git -C oxc bundle create ../Oxc-branches.bundle "${refs[@]}" ^main
git -C oxc bundle verify ../Oxc-branches.bundle
python3 package.py
