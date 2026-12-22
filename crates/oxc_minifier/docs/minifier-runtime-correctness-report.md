# Oxc minifier runtime correctness

**No confirmed correctness defect in 396 comparisons.** The highest priority for further testing is parameter writes through mapped `arguments`, followed by argument evaluation in immediately invoked function expressions (IIFEs). Both areas changed recently and can silently change application results if optimized incorrectly.

## Confirmed regressions

None identified. The comparison ran original and minified JavaScript at [one Oxc revision](https://github.com/oxc-project/oxc/commit/bebe76c7910d98dc74eec338541c27e54c73a406). It did not compare releases or establish when any behavior began.

## Unverified follow-up opportunities, ranked by potential impact

Confidence is high in the observations for the selected inputs. The ranking reflects judgment about application impact and the recency of related changes. There is no direct evidence of an outstanding defect in any row.

| Priority | Area and potential impact | Evidence at the tested revision | Next check |
| --- | --- | --- | --- |
| 1 | Parameter writes can silently change values read through an alias of `arguments`. | [#27494](https://github.com/oxc-project/oxc/pull/27494) addressed mapped arguments. All 90 [binding comparisons](../../../napi/minify/test/mapped-arguments.test.ts) matched. | Combine captured writes with redeclarations and aliases. Compare sloppy and strict execution separately. |
| 2 | IIFE argument propagation can change call order, duplicate work or suppress a throw. | [#27434](https://github.com/oxc-project/oxc/pull/27434) changed constant-argument IIFE elimination. Of 138 [inline comparisons](../tests/peephole/inline.rs), two differed only in function source text. | Check nested calls and reentry with ordered side effects and throwing arguments. |
| 3 | Removing unused expressions or parameters can skip an initializer or getter. | 20 [alternate syntax](../tests/peephole/substitute_alternate_syntax.rs) and 58 [unused expression](../tests/peephole/remove_unused_expression.rs) comparisons produced one diagnostic wording change. | Exercise rest destructuring with defaults and observable property reads. |
| 4 | Built-in folding can suppress exceptions or change strings. | All 22 [built-in](../../../napi/minify/test/throwing-builtins.test.ts) and 68 [string folding](../../../napi/minify/test/string-folding.test.ts) comparisons matched. | Extend coverage of malformed URI input and evaluation order during concatenation. |

If a mismatch appears, reduce it and compare the same input and settings before and after the relevant change. A recent fix alone does not establish a regression.

## Longstanding issues and reviewed differences

No longstanding defect was established. Three differences were directly observed and explained with high confidence.

- [Inline fixture, line 198](../tests/peephole/inline.rs#L198) coerces a function to a string during addition. In two runs, printing changed whitespace and mangling also changed the function name. This is observable to programs that depend on exact function source text. The fixture checks that the redeclared function survives parameter propagation.
- [Unused expression fixture, line 549](../tests/peephole/remove_unused_expression.rs#L549) called a rest array as a function. Both versions threw `TypeError`. Mangling changed the diagnostic from `a is not a function` to `e is not a function`.

## Evidence and limits

The locally built `minifySync` binding ran under Node.js 24.19.0 with mangling both enabled and disabled. Counts include configuration variants of the same input. Each execution used a fresh VM context and a one-second timeout. The comparison recorded console output, exceptions, selected result values, module exports and ordered effects from controlled callbacks. Script and module execution followed fixture conventions, including strict script execution for the mapped-arguments module cases.

The three linked Node test files passed all 118 tests under Vitest 5.0.3. Running `cargo test --locked -p oxc_minifier` with Rust 1.100.0 yielded 765 passes and 26 ignored tests.

These results cover selected deterministic inputs. They exclude browser execution, the full fixture corpus and historical comparisons. The linked tests supply the inputs. The separate differential runner is outside this documentation-only change.

Prepared with AI assistance.
