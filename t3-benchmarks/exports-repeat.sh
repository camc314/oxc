set -euo pipefail
cd /workspace/bench
node --expose-gc exports.mjs exports-final head >../runs/exports-final.log
node check.mjs exports-final raw > ../runs/exports-final-raw.sha
diff ../runs/{head,exports-final}-raw.sha
cd ..
python3 compare.py exports-final 6 raw exports-final head >runs/exports-final-ab.log
