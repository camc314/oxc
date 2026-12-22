// Reduced from d3-array's range.js. The assignment in the condition writes
// to the hoisted binding before the compiler visits its declaration.
function f(x) {
  'use memo';
  x = (n = x) ? 1 : 0;
  var n = x;
  while (x) x--;
  return n;
}
