# Oxc comment attachment and printing

**Fix the minified arrow case first.** A valid arrow can become invalid JavaScript when the printer drops its parameter parentheses. I also found silent comment loss in ordinary pretty output, including JSDoc, and second prints that move a comment to a different expression.

Tested [oxc-project/oxc at 76dc0b7d](https://github.com/oxc-project/oxc/tree/76dc0b7df1c990488b8112c0a0e6b302ff3eeda3) with the Rust parser and code generator. No transforms or printer changes were applied.

| Observation | Distinct mutated inputs | Runs across options | Where to start |
| --- | ---: | ---: | --- |
| Invalid first print | 10 | 20 | Single-parameter arrows, minified |
| Missing comments | 136 | 544 | Nested `else if`, TypeScript parameters and parameter lists |
| First and second prints differ | 465 | 955 | 914 runs with `preserve_parens: false`, 41 with it enabled |
| Order changed on first print | 162 | 546 | Review separately, since relocation can be intentional |
| AST comparison flagged a difference | 16 | 64 | All explained by the arrow function `pife` flag |

The full sweep checked **173,180** combinations of input and options from 198 small seeds. It flagged 2,121 runs. Categories overlap. Several runs can expose the same bug, and the corpus deliberately overrepresents tricky syntax. Even with both parser and printer defaults, 136 inputs lost comments and 22 were unstable.

## 1. A line break before the arrow makes the output invalid

The following input parses successfully. The comment must be on its own line after the comma.

```js
(x,
//a
)=>x;
```

With `CodegenOptions { minify: true, ..Default::default() }` the output is

```js
x//a
=>x;
```

Oxc reports “Line terminator not permitted before arrow”. Node 26.15.1 also rejects the output. This reproduces with both parser settings, with `async`, with a block body, in a variable initializer or return, and with a legal line comment (`//!a`). The ordinary pretty printer keeps the parentheses.

**Why it happens.** The parser attaches the comment as dangling on `FormalParameters`. The [arrow printer](https://github.com/oxc-project/oxc/blob/76dc0b7df1c990488b8112c0a0e6b302ff3eeda3/crates/oxc_codegen/src/gen.rs#L2233) checks the single item's leading and trailing comments when deciding whether to remove the wrapper. The [parameter list](https://github.com/oxc-project/oxc/blob/76dc0b7df1c990488b8112c0a0e6b302ff3eeda3/crates/oxc_codegen/src/gen.rs#L951) still emits its own dangling comment after the item. Without a closing `)`, the newline falls directly before `=>`.

**Regression target.** Keep the wrapper when the list has a dangling line comment. Check both `//` and `//!` with comments enabled, including the second print. Reproduce with the filter `'(x,)=>x;'`.

## 2. Three paths discard comments on surviving nodes

All three reproduce with normal and minified whitespace and both values of `preserve_parens`. Every one of the 544 comment mismatches lost at least one marker. No duplicate was observed.

| Path | Input | First print, pretty | Runs |
| --- | --- | --- | ---: |
| Nested condition | `if(x);else if/*a*/(y);` | `if (x);\nelse if (y);` | 248 |
| Type parameter modifier | `function f<const /*a*/T>(){}` | `function f<const T>() {}` | 236 |
| Trailing comma in a type parameter list | `type T<A,\n//a\n>=A;` | `type T<A> = A;` | 60 |

Here and below, `\n` inside a table cell denotes a real newline. Final pretty-print newlines are omitted.

- **Nested condition.** The owner is the inner `IfStatement`, placement dangling. Normal [statement dispatch](https://github.com/oxc-project/oxc/blob/76dc0b7df1c990488b8112c0a0e6b302ff3eeda3/crates/oxc_codegen/src/comment.rs#L361) merges these comments into the leading group. The [recursive branch](https://github.com/oxc-project/oxc/blob/76dc0b7df1c990488b8112c0a0e6b302ff3eeda3/crates/oxc_codegen/src/gen.rs#L306) prints just the leading and trailing slots around `print_if`. Consume the dangling slot there too. A JSDoc marker disappears the same way. A legal block comment survives at EOF through the [license fallback](https://github.com/oxc-project/oxc/blob/76dc0b7df1c990488b8112c0a0e6b302ff3eeda3/crates/oxc_codegen/src/comment.rs#L396).
- **Type parameter modifier.** The comment after `const` leads the name's `BindingIdentifier`. In `type T<in /*a*/out U>={x:U};` the comment instead dangles on `TSTypeParameter`. The [type parameter printer](https://github.com/oxc-project/oxc/blob/76dc0b7df1c990488b8112c0a0e6b302ff3eeda3/crates/oxc_codegen/src/gen.rs#L4501) prints trailing comments on the name, while [the identifier](https://github.com/oxc-project/oxc/blob/76dc0b7df1c990488b8112c0a0e6b302ff3eeda3/crates/oxc_codegen/src/gen.rs#L1609) only prints its spelling. Cover both ownership paths when adding emission points. Classes and interfaces reproduce this too.
- **Type parameter list.** The own-line comment belongs to `TSTypeParameterDeclaration`, placement dangling. The [list printer](https://github.com/oxc-project/oxc/blob/76dc0b7df1c990488b8112c0a0e6b302ff3eeda3/crates/oxc_codegen/src/gen.rs#L3877) emits each parameter and closes the list without draining that slot. A TSX arrow such as `const f=<T,\n//a\n>(x:T)=><A/>;` keeps the comma but still loses the comment. Test both TS and TSX before closing `>`.

## 3. A second print can change what the comment describes

The following are pretty prints with `preserve_parens: false`. All reparse and retain the marker. Reconstructing grouping outside the comment changes which node owns it on the next parse.

| Input | First print | Second print |
| --- | --- | --- |
| `(a+b/*a*/)*c;` | `(a + b) /*a*/ * c;` | `(a + b) * /*a*/ c;` |
| `(a,b/*a*/)();` | `(a, b) /*a*/();` | `(a, b)(\n\t/*a*/\n);` |
| `<A>{(/*a*/a,b)}</A>;` | `<A>{/*a*/ (a, b)}</A>;` | `<A>{(a, b)/*a*/}</A>;` |

The first marker moves from trailing on the inner binary expression to dangling on the outer one, then leading on `c`. The [binary printer](https://github.com/oxc-project/oxc/blob/76dc0b7df1c990488b8112c0a0e6b302ff3eeda3/crates/oxc_codegen/src/binary_expr_visitor.rs#L275) prints dangling comments after the operator. The second becomes a dangling [call comment](https://github.com/oxc-project/oxc/blob/76dc0b7df1c990488b8112c0a0e6b302ff3eeda3/crates/oxc_codegen/src/lib.rs#L1171) inside empty arguments. The third becomes a dangling [JSX container comment](https://github.com/oxc-project/oxc/blob/76dc0b7df1c990488b8112c0a0e6b302ff3eeda3/crates/oxc_codegen/src/gen.rs#L3274).

The clearest example is `[a,(/*a*/b,c),d];`. A leading comment on the sequence becomes dangling on the array, then trails the unrelated identifier `d`. Compare the two [array prints](https://github.com/oxc-project/oxc/blob/76dc0b7df1c990488b8112c0a0e6b302ff3eeda3/crates/oxc_codegen/src/gen.rs#L1966) below.

```diff
 [
   a,
-  /*a*/ (b, c),
-  d
+  (b, c),
+  d /*a*/
 ];
```

Test keeping comments inside reconstructed parentheses, then check that the first and second prints are byte-identical. Include a pair of markers so an inversion is visible.

### Instability with default parser options

- **Trailing commas.** `enum E{A,\n//a\n}` prints with `//a` on its own line after `A`, then as `A //a`. The [enum](https://github.com/oxc-project/oxc/blob/76dc0b7df1c990488b8112c0a0e6b302ff3eeda3/crates/oxc_codegen/src/gen.rs#L5041) omits the last comma. The comment changes from dangling on the body to trailing on the member. [Tuples](https://github.com/oxc-project/oxc/blob/76dc0b7df1c990488b8112c0a0e6b302ff3eeda3/crates/oxc_codegen/src/gen.rs#L4033) behave similarly with `type T=[A,\n//a\n];`.
- **Two comments.** In `function* f(){yield/*a*/* //b\ny;}`, the first print puts `/*a*/` directly inside `yield* (`. The second places it on a new line. The first parse has two owners, the second groups both comments on `y`. Sparse arrays also show movement, for example `[,/*a*/,//b\n];`.

## 4. Review signals and exclusions

**Order.** `do/*a*/;while//b\n(x);` becomes `//b\ndo /*a*/ ;\nwhile (x);`. Both markers survive, but the dangling loop comment moves before the body's leading comment. Imports and exports also show reversals. There were 546 runs with reversed order on the first print and 44 on a changed second print, measured against the input. Nearby movement is allowed by [#31578](https://github.com/oxc-project/oxc/pull/31578), so review these separately from loss.

**AST flags.** All 64 AST alerts involved `function f(){return (x,)=>x;}` with a comment before the arrow expression. Codegen adds parentheses around the returned arrow. Oxc [records this as `pife`](https://github.com/oxc-project/oxc/blob/76dc0b7df1c990488b8112c0a0e6b302ff3eeda3/crates/oxc_parser/src/js/cover.rs#L777), even with explicit parentheses disabled. In a separate check, clearing only that flag on the reparsed output made every comparison equal. No other structural change was confirmed.

## Reproduce from the repository root

```sh
cargo run --locked -p oxc_codegen --example comment_fuzzer -- '(x,)=>x;'
cargo run --locked -p oxc_codegen --example comment_fuzzer > single.tsv
cargo run --locked -p oxc_codegen --example comment_fuzzer -- --pairs > full.tsv
```

[The fuzzer](main.rs) prints only flagged runs to stdout. The tab-separated fields are issue labels, whitespace mode, parentheses mode, seed, input, first print, second print and diagnostic. Strings use Rust debug escaping. If the first print fails to parse, the second print is empty. Counts go to stderr. Findings are data and do not cause a nonzero exit. An invalid or unstable clean seed fails the run.

- [Seeds](seeds.txt) are one comment-free program per line, prefixed with `js` (module), `ts` or `tsx`. The corpus contains 127 JS, 60 TS and 11 TSX programs. Add a line to extend it. The optional positional filter matches the unmodified source.
- Oxc's token spans give insertion points before each token and at EOF. Seven single mutations cover ordinary inline and own-line comments, JSDoc and legal comments. `--pairs` also tries a block and a line comment in both orders at every pair of positions, including the same position. The single sweep checked 60,340 runs and skipped 2,520. The combined sweep includes those runs and skipped 11,736 in total.
- Each seed must round-trip cleanly in all four modes. Mutants must pass parsing and semantic syntax checks, contain exactly the injected comment spans and match the clean AST using the generated `ContentEq` with parentheses stripped. This filters out changes such as automatic semicolon insertion and JSX text. The printer uses the requested parentheses mode and keeps comments even when minifying. The convenience constructor `CodegenOptions::minify()` disables comments.
- Reparse the first print, compare the AST, compare raw comment spans as a multiset and check order separately. Print again and recheck the second output if the bytes differ. I independently parsed the inputs and outputs of all 1,546 flagged JS runs with Node 26.15.1's `vm.SourceTextModule`. It rejected exactly the 20 outputs flagged by Oxc. No generated code was executed.

**Scope.** The recent changes moved printing to [node IDs](https://github.com/oxc-project/oxc/commit/8d992cbc9bf1a976f863ca59521e9bee142064c3), [removed the ordinary EOF fallback](https://github.com/oxc-project/oxc/commit/123dbb50fe60ad1b17015ff04ec9e888b516e6d0), and [changed printing of stripped operands](https://github.com/oxc-project/oxc/commit/636ae919f8d76d10e3a4fdce1103cb55f74efac2). These explain the checks chosen here. This is a snapshot of the tested revision, without a regression bisect. The sweep does not cover transforms, special annotation policies, the JS printer, Oxfmt, runtime equivalence or arbitrary input programs. For follow-up tests, extend [the existing comment round-trip suite](https://github.com/oxc-project/oxc/blob/76dc0b7df1c990488b8112c0a0e6b302ff3eeda3/crates/oxc_codegen/tests/integration/comments.rs#L7).
