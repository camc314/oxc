# Cargo can reuse a fresher artifact with a different worktree's source path.
# Refresh mtimes for every crate involved in native parser experiments.
set -euo pipefail
for lib in oxc_data_structures oxc_estree oxc_str oxc_allocator oxc_ast oxc_ast_visit oxc_parser oxc_napi; do
  touch -c "crates/$lib/src/lib.rs"
done
touch -c napi/parser/src/lib.rs
