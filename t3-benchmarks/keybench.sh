set -eu
. ./env.sh
python3 keybench.py
rustc -O --edition 2024 keybench.rs
./keybench | tee runs/keyword.log
