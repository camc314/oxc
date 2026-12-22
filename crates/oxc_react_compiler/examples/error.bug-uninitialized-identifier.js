// Reduced from d3-array@3.2.4/src/range.js in the reconstructed corpus for
// https://github.com/oxc-project/oxc/actions/runs/50869561490 (shard 0007, index 70189).
// "use memo" selects this function like the original compilationMode: "all" workload.
//
// Reproduced at 949033f39bff1314a434fd988df05c039f16fd1a. Run from the repository root:
// cargo run --locked -p oxc_react_compiler --example react_compiler -- crates/oxc_react_compiler/examples/error.bug-uninitialized-identifier.js
//
// Expected: preserve the return value (1 for truthy inputs, 0 otherwise) or bail out.
// Actual: prune_non_escaping_scopes.rs:998:18 panics with "Expected identifier to be initialized".
// Keep outside the snapshot suite until the compiler can process this input.
function f(x) {
  'use memo';
  x = (n = x) ? 1 : 0;
  var n = x;
  while (x) x--;
  return n;
}
