# Oxc parser experiments on T3 Code

Started 13 December 2026 at 23:32 UTC. Finished 14 December 2026 before 09:00 UTC. This report preserves each round, including negative results. UK time is UTC in December.

## Final findings

**The biggest ordinary raw gain was already on upstream main.** In the final comparison, npm took 4.264 s and main took 2.525 s per corpus pass, a 40.79% lower median. Main won all 20 pairs against npm and had the lowest overall median among the five builds. None of my changes established a reliable end-to-end win for ordinary fresh JS parsing.

For consumers of raw tokens, the [combined reader](patches/raw-tokens-members.patch) was 12.53% faster by paired median over 16 token-count pairs (12 wins). With a full token walk it was 0.36% slower (4/8 wins). For native JSON consumers, the [guarded writer](patches/identifier-json-stack.patch) reduced the isolated compact median by 33.83% and won 12/12. Fresh default JS split 4/8 after deserialization. I would evaluate those changes separately on the intended workload.

| Local branch after main | Best-supported improvement | Limitation |
| --- | --- | --- |
| `perf/raw-tokens-members` | 12.53% paired reduction on fresh raw parses with token counts, 12/16 wins | With traversal, 0.36% slower paired and 4/8 wins |
| `perf/indentation-words` | 21.32% lower median for 64-space LF indentation, 31/32 wins | 4.18% slower without indentation. Pure Rust results varied |
| `perf/raw-member-dispatch` | 3.87% paired reduction in JS decode CPU, 22/32 wins | 17/24 fresh wins with the benchmark option, 8/16 with the current option |
| `perf/identifier-json-stack` | 33.83% lower isolated compact median against main, 23.94% lower ranged median against its parent | Compact tied with parent. Fresh default JS split 4/8 against main |
| `perf/simd-identifier-scan` | 30.02% lower native median for 256-byte identifiers | 10.54% slower for mixed names, 9/20 fresh wins |
| `perf/napi-utf16-bound` | 50.69% lower native median for a 65,536-unit ASCII comment | Up to 128 KiB extra source reservation per request. Lost 5 of 6 fresh pairs. Exclude from default build |
| `perf/async-raw-queue` | 51.12% paired elapsed reduction for 32,768 queued tiny parses | Only for asynchronous raw transfer with a backlog |
| `perf/raw-token-array` | 27.67% lower token conversion median, 6.54% lower full median | Only with experimental tokens and raw transfer. With an extra token walk, 3/8 wins |
| `perf/napi-export-runs` | 24.83% lower native median for 512 separate local exports | Mixed export cases slowed down |
| `perf/simd-strings` | 20.09% lower median for 64-byte quoted strings, 36.52% lower for 256 bytes | Short escaped strings can regress. 10/20 fresh raw wins |
| `perf/bulk-quoted-text` | 52.21% lower native median for 4,095-byte quoted strings | Plain 64-byte strings slowed 11.60% |
| `perf/raw-ascii-prefix` | 46.02% lower JS decode median for a 64 KiB comment with late Unicode | 6/12 fresh raw wins, 6.98% higher paired decode CPU |
| `perf/compact-identifiers` | 8.24% lower compact JSON median, 11.01% lower with ranges | 6/8 fresh JS wins in the first build, wide variation |
| `perf/typed-json-objects` | 13.17% lower isolated compact output median | 2/6 fresh JS wins |
| `perf/compact-json-stack` | 24.95% lower compact output median, 8.91% lower native elapsed median | 6/12 fresh wins over main, 5/12 over spans |
| `perf/raw-reader-stack` | 3.51% paired reduction in warm raw elapsed time, 10/12 wins | 6.20% paired slowdown in fresh processes vs main |
| `perf/shared-deserializers` | 1.99% paired reduction in warm raw CPU, 19/24 wins | 9/20 fresh wins |
| `perf/small-radix-bigint` | 32–46% lower medians for arrays of short nondecimal BigInts | 26 such literals in nine T3 files |

### How to use the patches

Both the full evidence ZIP and the smaller patch ZIP contain [a branch index](evidence/branch-index.md) with ordered commit IDs and a link to every patch. Each patch starts from upstream `f6bebcc9` and includes its dependencies. `perf/combined` contains the keyword, timer and buffer changes. `perf/compact-json-stack` contains compact spans and a port of the typed object prefix change. `perf/json-export-stack` also includes the compact JSON stack, plus the N-API export grouping. `perf/raw-reader-stack` includes `perf/combined` and a port of `perf/shared-deserializers`. `perf/identifier-json-stack` adds the guarded identifier writer to the compact JSON stack. See the branch index for the exact parent of each retained final combination. The final token combination starts with the member reader. Apply each stack once. The opt-in `perf/external-json` patch is included for review of a rejected implementation with high memory cost. Independent series start directly at main. The two string-scanning branches overlap, as do the standalone JSON writers. Each is a separate experiment. The bundle requires the same base.

To inspect just the code and commit messages, download `Oxc-patches.zip`. Start with [the replay guide](REPLAY.md) in the full evidence ZIP for clean release builds. The full `Oxc-evidence.zip` adds the per-pass traces, scripts, validation logs, rejected prototypes and Git bundle. Run `sha256sum -c Oxc-SHA256SUMS.txt` from a directory containing the report, OVERVIEW.md, both ZIPs and the bundle to verify the downloads.

See [the short report](OVERVIEW.md), [the independently recalculated table](evidence/verified-timings.md) and [the final comparisons](#final-checks-on-14-december). The earlier runs below document the published baseline and the individual lexer, transfer, import and export changes. Each comparison uses its own control. Avoid comparing times between unrelated runs. The final sections cover the latest changes, failures and validation.

### How much do fresh passes vary?

For each round I calculated 100 × (1 − trial time / control time). Positive values indicate a faster trial. The middle half of the observed paired reductions is shown below. These quartiles describe variation across runs and are not confidence bounds. Both arms used all 8,662 files with no failures and 163,777 statements. Token runs used the same tokens-enabled native binary on both arms.

| Fresh-process comparison to local main | Wins | Lower quartile | Median | Upper quartile |
| --- | ---: | ---: | ---: | ---: |
| Raw with tokens, preallocated token array | 14/16 | 3.68% | 5.20% | 8.04% |
| Default, N-API export grouping | 8/12 | −1.37% | 2.74% | 4.98% |
| Default, compact JSON stack | 6/12 | −2.81% | 0.11% | 4.57% |
| Raw, shared identifier readers | 9/20 | −17.31% | −0.83% | 9.95% |
| Raw, combined with shared readers | 3/8 | −16.12% | −6.20% | 2.12% |
| Raw, shared SIMD matcher for strings | 10/20 | −6.50% | −0.37% | 8.73% |
| Default, compact identifier writer | 6/8 | −0.58% | 5.75% | 10.37% |
| Raw, member reader with current option | 8/16 | −12.12% | −1.10% | 17.33% |
| Raw, member reader with benchmark option | 17/24 | −2.28% | 7.22% | 13.44% |
| Raw, SSE2 identifier scan | 9/20 | −13.90% | −1.23% | 3.87% |
| Default, guarded identifier stack | 4/8 | −3.27% | 1.42% | 8.69% |

Run `python3 paired-spread.py` to regenerate `evidence/fresh-0430-spread.log`. For the next three rows, use `python3 paired-spread.py raw head rawmix rawmix`, `python3 paired-spread.py raw head simdquotes simdquotes simdquotes-repeat` and `python3 paired-spread.py json head identjson identjson`. The scanner and earlier rows pool two comparisons in opposite starting orders. The identifier writer and the combined readers each use one balanced series. For consumers using the benchmark's ordinary settings, the evidence does not yet establish a repeatable overall speedup over local main.

The last four rows come from `evidence/currentmember-fresh.log`, `evidence/member-pooled.log`, `evidence/idscan-stats.log` and `evidence/identstack-stats.log`. See the 07:30 UK section for an additional check grouping every pair of forward and reverse rounds.

## First checkpoint

**At this first checkpoint, the strongest candidate was the Rust keyword classifier.** It removed unsafe loads, reduced isolated lookup time by 26%, and won the first five default trials. That default-mode gain did not hold in a repeat. Most of the observed raw-transfer advantage over the published package already exists on upstream main. Do not add the microbenchmark percentages together.

| Build | Raw median, 8 runs (s) | Default median, 5 runs (s) | Successful files |
| --- | ---: | ---: | ---: |
| Published 0.162.0 | 2.791 | 11.272 | 8,662 |
| Local main | 1.662 | 11.439 | 8,662 |
| Keyword classifier | 1.591 | 11.111 | 8,662 |
| Keywords + timer + direct write | 1.673 | Same default code as classifier, not rerun | 8,662 |

These are fresh-process comparisons within each column, with order reversed each round. See `runs/combined.log` and `runs/json-control.log`. The classifier beat local main in 5/5 default passes, reducing median time 2.9%. It beat main in 4/8 raw passes. The raw medians differed by 4.2%, while the median of paired percentage reductions was just 0.03%. Small changes in host load can dominate the result. The combination of two JS optimizations with the classifier was effectively tied with main. Prefer the independent classifier branch for further trials.

**Repeat trial.** In the eight additional default pairs with reversed starting order (`runs/confirm.log`), main took 11.117 s and the classifier 11.357 s, with 3/8 wins. Across both default trials the medians were 11.210 and 11.249 s, 8/13 wins and a median paired reduction of 1.31%. Across the two raw trials, main and classifier medians were 1.658 and 1.578 s, 9/16 wins and a median paired reduction of 1.85%. These pooled figures are descriptive, as the surrounding competitors differed. The focused wins are better supported than any end-to-end claim.

The raw and default classifier digests both matched main. The combination matched the raw digest. Fresh Oxc passes checked every file and counted 163,777 top-level statements. These checks test the T3 workload and specific edge cases, not every possible AST or runtime.

## Protocol

- Benchmark checkout `9490a6c637f07d6dc42362c275c503c3cd088e9a` in /workspace/bench, npm ci, T3 Code `3e9ce2748b9bccd10cd839a2ccbf1d28728054cd`. 8,662 files, 163,777 top-level statements. Each pass warms on 128 files, calls GC, then constructs a JS AST for each preloaded input and consumes program.body.length. No lazy AST substitution.
- Oxc `f6bebcc93578755daa0e9701e19090cefb0fd284` (main, /workspace/oxc), Rust 1.100.1, cargo build --locked --release -p oxc_parser_napi --features allocator. Both npm and local package metadata say 0.162.0. Linux x64 on AMD EPYC 9V74, four CPUs of quota, Node 24.22.3.
- Unmodified seven-way runner output in bench/results. Use the interleaved Oxc measurements for decisions. From /workspace, source env.sh and use `bash snapshot.sh NAME` after a build, then `python3 compare.py TAG 5 raw,json head NAME`. Use a fresh TAG for each new experiment. The local pass and parser adapters differ from upstream only by import resolution. Each version runs in a separate process, reversing order each round. Individual timings are under runs/TAG. Run comparisons sequentially without concurrent builds.
- From bench, `node check.mjs NAME raw` or `json` hashes serialized programs, module records, comments and diagnostics on all inputs plus 80 extra probes. Compare within each mode to head. `node --expose-gc native.mjs NAME` isolates the native portion of raw transfer including encoding and buffer management, excluding conversion into JS objects.

## Baselines

| Parser | Successful files | Clean suite median (s) | Isolated Oxc median (s) |
| --- | ---: | ---: | ---: |
| yuku | 8662 | 2.141 | |
| @swc-next/parser | 8662 | 2.552 | |
| Oxc npm raw | 8662 | 2.856 | 2.504 |
| Oxc local main raw | 8662 | | 1.405 |
| @babel/parser | 8662 | 8.575 | |
| Oxc npm default | 8662 | 11.059 | 10.961 |
| Oxc local main default | 8662 | | 10.788 |
| @swc/core | 8662 | 15.429 | |
| acorn | 8656 | 32.049 | |

The clean suite ran without competing builds (runs/clean). The first suite overlapped with compilation (runs/original) and is retained for audit only. Do not rank across columns. The paired comparison (`runs/baseline.log`) had no concurrent build. Upstream raw won 5/5, 43.9% lower median elapsed time. Default won only 2/5 and the median paired change was 1.32% slower despite the lower overall median. These upstream differences include packaging and build differences. None are attributed to the experimental branches.

## Screening and follow-up

`bench/batch.mjs` is a secondary test. It loads two local builds in the same process, warms them for two complete passes, and alternates them every 64 files. For each pass it sums main-thread CPU time and elapsed time separately. GC, shared process state and V8 specialization differ from the original fresh-process benchmark. Conclusions about this test do not replace the original wall-clock results.

- **PGO** (`experiments/build-pgo.sh`, copy into napi/parser/scripts before use) trained both transfer modes on 7,268 tracked Oxc sources, excluding symlinks. It produced identical output on both checks. Raw changed from 1,652.56 to 1,645.46 ms (8 fresh pairs), default from 10,932.73 to 10,827.50 ms (5). Native thread CPU in the 12-pass batch test rose from 579.05 to 597.00 ms, raw from 1,148.56 to 1,186.35 ms, and binary size from 2,526,816 to 2,973,280 bytes. Rejected.
- **One-element vectors** returned a literal array instead of allocating Array(len) and running the loop. AST generator outputs matched the baseline digest. Raw times of 1,652.56 vs 1,637.63 ms across 8 passes looked encouraging but CPU changed by just 0.05%, 6/12 wins, and batch wall time worsened. Rejected.
- **Chunk scanning** with a 32-byte iterator and .any() was much slower (5.70 vs 20.12 ms per input set in a focused benchmark). We tested 12 combinations of chunk sizes and predicates. See runs/sweep.log. Warm test repeats each source 10 times before advancing to the next file. The cold test processes all files in sequence before repeating. Both report milliseconds per pass through all source bytes and bypass parsing and JS.

## Isolated branches off f6bebcc9

- `perf/utf16-chunks` at `6dec2dd1` replaces the unsafe pointer scan with 64-byte chunks and an explicit byte predicate. A multibyte character spanning two blocks is counted at its leading byte exactly once. Warm median 2.677 → 2.225 ms per corpus and sequential scan 5.663 → 5.298 ms. The 8-pass raw median went 1579.64 → 1607.74 ms, and native CPU rose 1.24%. Keep separate unless a larger experiment confirms a parser benefit. All 5 all-feature crate tests and Clippy passed. Default features exposed zero tests.
- `perf/refresh-buffer-timer` at `54f4a485` reuses the unref'ed Node cache timer across synchronous calls. The cache-only benchmark decreased from 25.038 to 16.340 ms per 100k cycles, 15/16 wins. Corpus median 1512.68 → 1512.55 ms, effectively tied. In 12 batched runs raw CPU decreased 1099.76 → 1081.17 ms and elapsed time 1101.47 → 1098.39 ms. Initial small-file test was 10.4% faster but the batch repeat was flat. Reusing a timer can retain the original async context longer. 120,061 of 120,062 raw and lazy tests passed first time. The large antd.js fixture timed out at 5s and all 3 matching tests passed with a 30s timeout. Timer instrumentation verified refresh, expiry and concurrent async calls.
- For JS-only work use `bash js-snapshot.sh NAME WORKTREE` and check the .node digest matches head. An initial split-decoder experiment copied a coverage binary into the test directory. Discard that run and use splitRelease only.
- `perf/keyword-edges` at `71c87188` hashes the length and the two bytes at each end of identifiers, rejecting most non-keywords without packing the entire word. For words longer than four bytes the middle is compared on a candidate hit. Shorter words are covered by overlapping edge pairs. Compile-time collision checks and byte mutation tests cover all 87 spellings. No padding assumptions or unsafe loads are required.

### Keyword results

| Measurement | Before (ms) | After (ms) | Lower median | Wins |
| --- | ---: | ---: | ---: | ---: |
| Lookup on ASCII word candidates | 49.81 | 36.71 | 26.3% | 11/12 |
| Pure Rust, warm | 433.91 | 400.75 | 7.6% | 9/16 |
| Native transfer, batched thread CPU | 562.46 | 548.09 | 2.6% | 9/16 |
| Raw, fresh process | 1579.64 | 1435.61 | 9.1% | 5/8 |

The lookup experiment (`keybench.sh`) extracts 6,963,499 ASCII word candidates including comments and strings, restricted to keyword initials. It validates both classifications before alternating in ABBA order. This is an isolated stress test. A preliminary incomplete keyword list was discarded before the 87-keyword run. Pure Rust (`rustbench.sh`) uses the baseline parser in vectors and candidate in oxc, allocator reset, identifiers unhashed, one full warmup and four timed passes per process. It counts 163,773 Rust body entries. Directives are separate in Rust. Both native bindings count 163,777 JS statements. The 16 warm passes per version come from four process launches, not 16 independent processes.

The median of paired reductions was only 0.57% for pure Rust and 3.31% for fresh raw. End-to-end effect size remains uncertain. Parser tests passed (129 unit, 7 and 8 other passes with 14 ignored across suites), Clippy passed, conformance snapshots unchanged. Test262 passed 47,666 positive and 4,669 negative cases. Babel and TypeScript retain existing snapshot failures. The raw digest matches main. See runs/keyword.log, runs/rust-only.log, runs/batch-native-edges.log and runs/rust.log.

### Additional JS trials

- Inlining independent children directly into object literals made the fresh median worse (1595.37 → 1673.14 ms). Batch CPU also rose by 4.08%. This is a rejected generator patch under experiments/inline.patch.
- Separating the slow string decoder from the ASCII slice path had nearly flat batch CPU (6/12 wins) and worse elapsed medians in fresh processes (1627.71 → 1787.34 ms). Rejected. Corrected splitRelease and inline outputs both matched the raw digest.

## Direct UTF-8 writes and combined trial

`perf/direct-buffer-write` (`738674d9`) reuses a Node Buffer view of the transfer arena and writes UTF-8 at the reserved offset, eliminating a per-file view and the object returned by TextEncoder.encodeInto. It preserves the fixed source limit, padding and memory-commit guard. A surrogate pair fits the existing reservation of three UTF-8 bytes per UTF-16 code unit. Byte comparisons covered NUL, non-BMP, lone surrogates and an input of 524,288 three-byte characters. Node on Linux was the only runtime tested.

- Source preparation and cache return took 35.887 → 32.030 ms per corpus, 20/24 wins. The 12-pass batch raw CPU median fell from 1157.47 to 1131.61 ms. The 8 fresh-process raw median rose from 1480.36 to 1521.07 ms. This is a measured copy improvement with uncertain total impact.
- The independent writer branch and `perf/combined` (`c3739b92`) each passed all 120,062 raw and lazy Vitest cases using the tokens build and a 60-second timeout. Their release raw digests matched main. Combined contains keyword, timer and writer. It excludes the UTF-16 trial.
- The independent patches all start at `f6bebcc93578755daa0e9701e19090cefb0fd284`. Apply the combined patch alone to reproduce that stack. The two JS-only branches leave the JSON path unchanged.

## Reproduction and evidence

The ZIP includes format-patch files, benchmark adapters, run logs, per-pass cumulative milliseconds, input lists, correctness digests, binary hashes, test logs and rejected generator trials. No upstream source corpus or built node modules are required in the archive. To import the bundle into an Oxc checkout containing the base commit, run the following from that checkout.

```sh
git bundle verify /workspace/Oxc-branches.bundle
git fetch /workspace/Oxc-branches.bundle 'refs/heads/perf/*:refs/remotes/experiment/perf/*'
```

For a new machine, use the pinned checkouts from the protocol and the benchmark README to set up npm dependencies and the corpus. Install Rust 1.100.1 and CMake. Run the unmodified benchmark first to populate results/files.json and the reference pass files. Put the adapters from the ZIP at the same paths under bench. Build each Rust revision separately in oxc and capture its native library with snapshot.sh before changing revisions. The following commands assume /workspace is the common parent, with main stored as head and the keyword revision as edges.

```sh
cd /workspace/oxc
cargo build --locked --release -p oxc_parser_napi --features allocator
cd /workspace
bash snapshot.sh edges
python3 compare.py repeat 8 raw,json npm head edges
cd bench
node check.mjs edges raw
node check.mjs edges json
```

The recorded timing commands for the four-way and default trials used separate tags, `combined` with eight raw passes and `json-control` with five default passes. Median paired change means the median of 100 × (1 − after / before) over aligned pass numbers. This can differ considerably from the percentage change between separate medians.

## Import-heavy modules · 00:30 UK session

### Match import specifiers in one pass

Branch `perf/group-imports` at `6b8c1f6a` is independent of the earlier trials, based on main `f6bebcc9`. Both JSON and raw transfer previously scanned the entire specifier list once per import declaration. Raw transfer also used the filtered iterator's **upper** size hint for each arena allocation. The new readers match consecutive specifier groups to sorted requests. Bare imports and empty lists consume no group. The existing request sort is unchanged. Matching now costs linear time in the number of declarations plus the number of specifiers.

| Declarations | Raw before → after (ms) | Default before → after (ms) |
| ---: | ---: | ---: |
| 16 | 0.0494 → 0.0378 | 0.121 → 0.121 |
| 128 | 0.0859 → 0.0709 | 0.822 → 0.821 |
| 512 | 0.591 → 0.257 | 3.906 → 3.370 |
| 1,024 | 1.813 → 0.546 | 8.297 → 7.160 |

The focused benchmark generates valid modules with two aliases per statement and 17 repeating source names. Each measurement includes parsing and JS AST materialization with metadata checks. Each size has ten alternating samples per variant, each sample covering about 4,096 declarations. Run `cd bench && node --expose-gc imports.mjs head group-clean`. At 1,024 declarations the clean build won 10/10 raw pairs and 9/10 default pairs. A larger case ran out of arena space before the old implementation could complete the trial. The table excludes that interrupted run.

The 8,662 T3 files contain 75,169 imports, 127,572 specifiers and only 11 files with at least 128 imports. The largest has 250. Summing per-vector reservations gives 3,067,642 entry slots before and 127,572 after, 95.8% fewer. This counts requested capacity. The full corpus did **not** establish a speedup. In six fresh three-way runs reversing order each round, raw medians went from 1.462 to 1.673 s, default from 11.186 to 11.440 s. Raw won three pairs and default two. Median paired slowdowns were 1.66% and 2.60%. See `runs/imports-clean.log` and `runs/import-audit.log`.

**Audit correction.** The first grouped build had a different SHA-256 after rebuilding from clean dependencies, so all timings above use the second build. The cause of the difference was not isolated. Treat the first `runs/imports.log` and `runs/imports-ab.log` as superseded. The first release and its lint-only cleanup had the same hash as one another. The source change was unchanged in the clean rebuild.

Both clean release digests matched. The 4,096-declaration raw case returned all 8,192 bindings. See `evidence/group-clean-comparison.log`. All 1,176 additional module-record combinations matched in sync and async calls, including malformed syntax, repeated sources, top-level await, Unicode and TypeScript. All 239,755 Vitest cases passed with raw, parent/range, token and lazy coverage. Clippy and formatting passed. The new test covers grouping in both modes.

### Where default parsing spends time

A single instrumented pass through all files with the main binding attributed 1.715 s to native parse and serialization, 0.476 s to metadata, 1.016 s to creating the JS string, and 7.051 s to JSON decoding and recovering RegExp and BigInt literals. Grouping the JSON strings by character width after timing revealed that 960 files with characters above U+00FF accounted for 0.467 s of the 1.016 s string transfer. These timings include GC effects. The extra scans between files change cache behavior. Use these figures to choose experiments, not to compare directly to fresh runs. Reproduce with `cd bench && node --expose-gc phases.mjs head`. In `runs/phases-head.log` the field named `bytes` actually counts JS UTF-16 code units.

### Build isolation

While setting up the span experiment I found that Cargo could reuse a newer local crate artifact from another worktree when both shared a target directory. A binary hash check caught a duplicate of the export-index build. I discarded that snapshot before any timing passes, forced recompilation and repeated the output checks. For independent builds, use separate Cargo target directories or refresh the affected source timestamps in the selected worktree before building. The `force-rebuild.sh` helper covers the Rust crates changed in this round. Verify the build log and the hash of the copied binary. The standalone serializer benchmark compiled the ESTree crate separately for both versions.

### Rejected JSON encoding experiment

The alternate N-API getter used Latin-1 for ASCII output. For non-ASCII strings from 8 KiB through 8 MiB it widened UTF-8 to UTF-16 using `encoding_rs` before calling N-API. Other strings followed the original conversion path. It required a second allocation of up to 16 MiB. On eight alternating passes through T3, getter-only median elapsed time increased from 1,172 to 1,464 ms. Median thread CPU rose from 1,169 to 1,455 ms. The fallback and allocation overhead outweighed any conversion gains on this host. Fresh default medians increased from 12.224 to 12.629 s, three wins in eight pairs and a paired median slowdown of 2.91%.

Both forms of the JSON string matched main on every file, including range offsets and literal fixes. The default output digest matched, as did 96 sync and async checks with Unicode, escapes, lone surrogates, and large inputs. The test also verified that taking the native getter a second time returns an empty string. See `experiments/json-encoding.patch`, `runs/batch-getter-encoding.log`, `runs/encoding-ab.log`, `evidence/encoding-unicode.log`, and `bench/getter.mjs`. The getter test prepares up to 32 native results at once before measuring string retrieval. The fresh comparison started with the candidate, so use `python3 paired-results.py encoding` for main-relative figures.

### Compact span serialization

Branch `perf/compact-json-spans` at `5c8a13e1` starts from main `f6bebcc9`. The compact ESTree writer can format both offsets once, reuse the digits in the optional range, and emit all contiguous fields with one capacity check. Numeric fields cannot create a RegExp or BigInt fix. The generic path still handles a span as the first field and handles pretty output. A dedicated Rust test covers both positions, a following field, ranges on and off, and the largest u32 offset.

| Preparsed corpus | Main median | Changed median | Lower median | Wins |
| --- | ---: | ---: | ---: | ---: |
| Compact JSON | 1,012.58 ms | 808.36 ms | 20.17% | 12/12 |
| Compact with ranges | 1,132.42 ms | 914.58 ms | 19.24% | 11/12 |
| Default JS end to end | 11,439.49 ms | 11,807.18 ms | −3.21% | 1/8 |

`estbench.sh` builds separate release binaries, with the original parser and ESTree code in `vectors` and the changed serializer in `spans`. Each binary parses all inputs once and converts offsets to UTF-16 outside the timed section. Four launches per version in ABBA order twice each contribute three timed samples per range setting after one warmup. This includes allocating the result string. The totals were exactly 1,251,033,389 and 1,498,854,290 UTF-8 bytes. Run `python3 est-stats.py` on `runs/estree.log`. The JS comparison used `python3 compare.py spans 8 json head spans`. Its paired median was **3.71% slower**. Keep the aggregate regression visible when evaluating the isolated serializer result.

All 28 ESTree tests passed, as did Clippy and formatting. Native JSON matched byte for byte for all 8,662 inputs with and without ranges, including the fix list. Comments, module records and the default output digest matched. See `bench/json-check.mjs`, `evidence/json-spans-check.log` and `runs/spans-ab.log`.

A second test alternating the two Node bindings every 32 files measured the native call alone, with string retrieval and JSON decoding outside the timer. Median elapsed time went from 1,492.47 to 1,403.12 ms, thread CPU from 1,496.52 to 1,416.81 ms, each with seven wins out of eight. Run `cd bench && node --expose-gc binding.mjs 8 head spans`. The second fresh JS comparison, reversing the starting order with `python3 compare.py spans-confirm 6 json spans head`, went from 11.780 to 11.635 s, five wins out of six. Combining both fresh trials gives 11.458 → 11.807 s, six wins in fourteen and a **0.70% paired slowdown**. Treat the branch as a Rust serialization win. There is no reliable improvement once the entire JS operation is included.

ESTree conformance snapshots were unchanged. Positive passes were 47,655/47,664 Test262, 35/39 acorn-jsx and 9,945/9,970 TypeScript. See `evidence/spans-coverage.log`, `runs/batch-binding-spans.log` and `runs/spans-confirm.log`.

### Index imported names for large export lists

Branch `perf/index-import-bindings` at `713af8c3` starts at `f6bebcc9` and is independent of the N-API import grouping change. It replaces a linear search for each local export with a first-binding-wins hash table for modules with 32 or more imports and 32 or more export entries. The original non-local shortcut and small-list search remain. This gives expected linear lookup work as both lists grow, in exchange for extra storage proportional to the import list until arena reset. The cutoff is a heuristic. Mixed modules may build an index even if few local references need it.

| Bindings | Before (ms) | After (ms) | Lower median | Wins |
| ---: | ---: | ---: | ---: | ---: |
| 32 | 0.0084 | 0.0083 | 1.8% | 10/12 |
| 64 | 0.0165 | 0.0145 | 12.5% | 12/12 |
| 128 | 0.0378 | 0.0286 | 24.3% | 11/12 |
| 512 | 0.3112 | 0.1073 | 65.5% | 12/12 |
| 4,096 | 13.6875 | 1.0244 | 92.5% | 12/12 |

Each generated module imports all names in one declaration, then exports them in one list. The timed operation includes source preparation and native raw parsing, returning the buffer to cache without decoding JS objects. Separate checks compare programs and module records in both transfer modes. Repeating the test with unrelated local exports at 4,096 entries took 15.5774 → 1.1478 ms. Reproduce with `cd bench && node --expose-gc reexport.mjs head indexed`. Each sample processes about 8,192 bindings. See `runs/reexport.log` and `python3 reexport-stats.py`.

Only 37 out of 8,662 files had at least 32 import and 32 export entries in public metadata, an upper bound on candidates from those counts. In six alternating fresh pairs the raw median was 1.519 → 1.418 s, three wins. Default was 11.770 → 11.217 s, five wins. Native batch thread CPU rose from 534.07 to 542.06 ms. These differences cannot credibly be attributed to so few files. The six additional three-way runs in `runs/import-audit.log` went in the other direction, raw 1.462 → 1.495 s and default 11.186 → 11.371 s, two wins each. Keep this as a large-module improvement. See `runs/indexed-ab.log` and `runs/batch-native-indexed.log`.

Both full digests matched. Unit tests covered duplicates, forward references and mixed local exports. All 129 unit tests, 7 integration tests and 8 active doctests passed. Clippy and formatting passed. Parser conformance snapshots were unchanged, including 47,666 positive and 4,669 negative Test262 passes. Existing Babel and TypeScript misses remain. A clean dependency rebuild reproduced main and this candidate byte for byte. See `evidence/audit-hashes.log` and `evidence/indexed-coverage.log`.

### Raw JS identifier dispatch

I generated early returns for the common identifier tags in expression, argument and property-key switches. This affected the eager parser and the shared linter generator. Output matched main. Raw medians across ten fresh pairs looked faster at 1.643 → 1.556 s, but there were five wins and a median **paired slowdown** of 0.42%. The 16-pass raw batch test had seven elapsed wins and a paired 0.36% slowdown. Extracting only decoding time by running both JS converters against each identical native buffer gave six elapsed wins in ten, a paired 0.38% reduction. This does not justify extra generator special cases. See `experiments/identifier-dispatch.patch`, `runs/dispatch-ab.log`, `runs/batch-raw-dispatch.log` and `runs/batch-decode-dispatch.log`. Reproduce the last test with `cd bench && node --expose-gc decode.mjs 10 head dispatch`.

### Raw JS string slicing

The second generator trial used `slice(start, end)` in place of `substr(start, length)` for ASCII source spans in the byte-indexed Latin-1 string. Both versions used exactly the main native library. The new reader won eight of ten fresh raw pairs, a 3.04% median paired reduction, yet the separate medians were 1.367 → 1.389 s. There were two large losses. In 12 full raw batch passes, thread CPU rose 1.25%, two wins. Timing only JS decoding of the same native buffer showed an initial 2.07% paired CPU reduction and a **3.87% paired slowdown** on reversing order. The repeat had only five CPU wins in twelve. The raw digest matched. This is an inconclusive candidate. See `runs/slice-ab.log`, `runs/batch-raw-slice.log`, `runs/batch-decode-slice*.log` and `experiments/raw-string-slice.patch`.

Once the conformance fixtures were linked, all 239,753 binding tests passed for the string reader with tokens, raw range, parent and lazy cases enabled. The initial missing-fixture setup error is retained for audit. I left this change out of the branch bundle because its measured benefit did not repeat reliably.

### Group local export records in raw transfer

For modules with exclusively local exports, the raw converter can take ownership of all entries directly if they share a single declaration. Otherwise, if the groups have strictly increasing statement starts, it can use an exact-length copy per group, bypassing the hash map and sort. Mixed and out-of-order records keep the existing fallback. The new binding test compares the two transfer paths for multi-binding, Unicode and mixed re-export cases. This experiment starts from main, independently of both import patches.

The first trial included source preparation and Rust raw parsing. At 2,048 exports, separate statements took 0.468 → 0.400 ms (11/12 wins), and one large statement took 0.275 → 0.229 ms (12/12). The mixed control took 0.497 → 0.493 ms (6/12). The 8-pair fresh raw median was 1.709 → 1.590 s, four wins and a 0.94% paired reduction. The native batch CPU comparison won five of twelve with a paired slowdown of 2.70%. This is an improvement for local-export-heavy inputs only. See `runs/exports.log`, `runs/exports-ab.log` and `runs/batch-native-exports.log`. Passing two arguments as slices after Clippy review changed the release hash. Both builds matched the full raw output digest.

Final branch `perf/raw-export-groups` at `531a6d83` passed Clippy, formatting and all 239,754 binding tests. At 512 exported names, native medians were 0.101 → 0.090 ms for separate statements and 0.061 → 0.055 ms for one statement, each winning 11 of 12 pairs. At 2,048 names the respective results were 0.988 → 0.655 ms and 0.324 → 0.316 ms. The effect size varied substantially. Six fresh raw pairs with reversed starting order were **slower** at 2.240 → 2.395 s, two wins and a 2.82% paired slowdown. While preparing this report I inadvertently repeated the focused test under the same filename. The first post-Clippy trial is preserved as summary rows in `evidence/exports-first-final-summary.txt`. The replacement raw log `runs/exports-final.log` shows 0.502 → 0.397 ms and 0.276 → 0.222 ms at 2,048 names, with 12/12 and 11/12 wins respectively. The six full-corpus pairs are unchanged and available in `runs/exports-final/`. See `evidence/exports-test.log` and `exports-repeat.sh`.

## 01:30 UK checkpoint

Four new branches contain focused improvements. None establishes a repeatable whole-corpus gain on this host. The export name index gives the clearest scaling benefit. Compact span output improves the measured native stage across the corpus. Test these independently before building any combined release. The next experiments should prioritize JS object creation, lexer scanning and avoiding redundant work for directive-free function bodies.

## 02:30 UK experiments

### Two rejected fast paths

| Change against main | Timed section | Main → trial, ms | Trial wins |
| --- | --- | ---: | ---: |
| Start short arrays empty and write indices | Decode an identical raw buffer, thread CPU | 539.13 → 569.55 | 4/12 |
| Same array change | Complete raw batch, elapsed | 1,155.42 → 1,162.81 | 3/12 |
| Same array change | Fresh raw pass | 1,530.95 → 1,554.62 | 5/10 |
| Direct dispatch of lowercase ASCII | Native raw call, elapsed | 556.59 → 573.12 | 4/16 |
| Same lexer change | Fresh raw pass | 1,464.47 → 1,442.41 | 6/10 |

Starting ordinary vectors of one to four elements with an empty array was intended to keep their V8 elements packed. The isolated decoder lost on elapsed time in 11 of 12 pairs. Jumping directly to the identifier handler for lowercase ASCII saved an indirect dispatch but added a test for other input. The native CPU median rose from 555.59 to 574.41 ms despite a slightly better fresh-process median. Both raw digests matched. Reverted both changes. See `experiments/packed-short.patch`, `experiments/direct-lowercase.patch`, `runs/{packed,lower}-ab.log` and their `runs/batch-*.log` files.

### Write the object prefix and type together

Independent branch `perf/typed-json-objects` at `3fe02c76` starts from `f6bebcc9`. The generator knows which objects begin with a fixed, JSON-safe type name. The compact serializer can write the opening brace, key, quotes and name in one reservation. It leaves the object in the same state as one with a completed first field, including the trace depth for later RegExp or BigInt fixes. Pretty output, escaped names and other serializers keep the ordinary field-writing behavior. The native library shrank from 2,526,816 to 2,518,624 bytes on Linux x64.

| Full corpus, median ms | Main | Typed | Reduction | Faster pairs |
| --- | ---: | ---: | ---: | ---: |
| Compact output from preparsed ASTs | 948.83 | 823.86 | 13.17% | 12/12 |
| Same with ranges | 1,100.78 | 1,050.20 | 4.60% | 11/12 |
| Native default call, thread CPU | 1,665.79 | 1,558.64 | 6.43% | 5/6 |
| Native default call, elapsed | 1,666.59 | 1,569.01 | 5.86% | 5/6 |
| Default API through JS consumption | 10,953.86 | 10,838.71 | 1.05% | 2/6 |

The paired median **slowed by 0.68%** through JS consumption. The 13.17% result applies to Rust serialization alone. V8 must still create and parse the same large strings. Report the separate costs when selecting a branch.

All 8,662 native programs matched byte for byte in both range modes, including fixes. Module records, comments, errors, and the full default digest with additional probes matched. The release binary rebuilt after the Clippy cleanup had the same SHA-256. The edge suite passed 256 sync and async comparisons spanning TS, JS, ranges, semantic diagnostics, escapes, Unicode and recovery. Formatting, Clippy, 28 ESTree tests, the AST and generator tests passed. Conformance snapshots remained unchanged with the same misses as the span experiment. See `evidence/typed-*.log`.

Reproduce with the original main binary as `head`, a main standalone executable at `estbench/vectors`, and the candidate checked out at `encoding`. Run `bash serializer-trial.sh typed encoding gen`, `bash native-trial.sh typed encoding json 6`, then `node json-check.mjs head typed` and `node literals.mjs head typed` from `bench`. Use a fresh output directory or substitute an unused tag. The standalone tests follow the same ABBA protocol as the span branch. Run `python3 est-stats.py runs/estree-typed.log`, `python3 stats.py` and `python3 paired-results.py typed`.

### Raw string reader repeat

Moving the UTF-8 and out-of-source handling into a separate helper repeated the earlier split experiment with the helper emitted in a different position. The main release library was identical. The digest matched. Full raw batch elapsed time went from 1,223.08 to 1,266.41 ms, three wins in twelve. Fresh raw got slower again, 1,465.60 → 1,523.22 ms, two wins in ten. Identical-buffer decoding was mixed, six CPU wins and eight elapsed wins in twelve. Reverted. See `experiments/slowstr.patch` and `runs/*slowstr*.log`.

### Skip trace tracking on files without RegExp or BigInt

This N-API experiment set a monotonic parser flag when constructing a RegExp or BigInt literal, allowing false positives during speculation. Files without either type used the plain compact serializer and the normal empty fixes wrapper. The analysis in `bench/fix-count.mjs` counted 6,912 eligible files covering 732,762,163 of 1,251,033,389 output bytes. Matching files accounted for roughly 80% of the file count but only 59% of bytes.

The native elapsed median fell 1,762.96 → 1,616.82 ms, four wins in six, and CPU went from 1,698.42 to 1,621.33 ms, three wins. The fresh JS medians were 11,545.46 → 11,491.31 ms, only two wins. The paired median **slowed 3.53%**. The second serializer instantiation increased the native binary size by 163,840 bytes, 6.48%. Adding public parser state and this much code was hard to justify with that result. The branch was reverted after the default digest, byte comparisons in both range modes and 256 sync/async probes matched. See `experiments/nofix.patch`, `runs/batch-binding-nofix.log`, `runs/nofix-ab.log`, `evidence/fix-count.log` and `evidence/nofix-*.log`. The initial compile failed on a missing mutable reference and was corrected before timing.

### Small binary, octal and hexadecimal BigInts

`perf/small-radix-bigint` at `de8ca96b` is independent of the other branches and starts at `f6bebcc9`. A nondecimal BigInt needs a decimal spelling in the AST. Once separators have been stripped, up to 128 binary digits, 42 octal digits or 32 hex digits always fit in a Rust u128. Those literals skip arbitrary-precision parsing and formatting. Longer inputs take the original path directly. Decimal inputs were already fast.

The first attempt tried u128 for every radix up to 128 characters. It saved time on small inputs but lost all 16 comparisons on 129-bit hex, **18.23% slower**, because those literals were parsed twice. The final version bounds the attempt separately for each radix and retains the original fallback on errors. See `experiments/radix-first.patch` and `runs/radix-numbers.log`.

| Array of 512 literals | Main, µs | Final, µs | Reduction | Wins |
| --- | ---: | ---: | ---: | ---: |
| Hex, 64-bit | 96.14 | 57.75 | 39.94% | 31/32 |
| Octal, 48-bit | 83.46 | 44.93 | 46.17% | 32/32 |
| Binary, 32-bit | 100.60 | 61.76 | 38.61% | 30/32 |
| Hex with separators | 147.54 | 100.58 | 31.83% | 32/32 |
| Hex, 128-bit | 162.97 | 91.61 | 43.78% | 32/32 |
| Hex, 129-bit fallback | 180.55 | 168.33 | 6.76% | 25/32 |
| Hex, 768-bit fallback | 831.16 | 809.97 | 2.55% | 19/32 |
| Decimal control | 27.71 | 27.70 | 0.05% | 15/32 |

These medians include raw source transfer and native parsing. The callback returns the buffer without building JS nodes. Each fresh process runs two warmup pairs and 16 measured pairs in alternating order. The second process reverses the starting order. Each sample averages 32 calls, or eight calls for the large case. Treat the fallback and decimal rows as controls. The improvement on small radix literals held in each run.

T3 has 173 BigInts, only **26 nondecimal literals in nine files**. Fresh raw was 1,636.96 → 1,674.46 ms (3/6), fresh default 11,674.58 → 11,389.13 ms (5/6). Raw batch CPU was split 8/16 and default native CPU split 3/6. The targeted result does not establish a T3 improvement. The Linux native library grew by 4 KiB.

The two digests matched main across all inputs and 80 probes. The tests verified 1,200 literals with JavaScript BigInt, covering separators, cases, leading zeroes and up to 1,025 bits. The script checks raw and default ASTs via sync and async APIs, 4,800 comparisons per order. Another 256 edge cases matched. Formatting, Clippy and parser tests passed. Test262 passed 47,666 positive and 4,669 negative cases. Existing Babel and TypeScript misses were unchanged.

Run `bash radix-final.sh` with the final worktree at `radix`, then `python3 paired-results.py radixlimit`. For pooled focused results concatenate `runs/radixlimit-numbers.log` and `runs/radixlimit-reverse.log` in that order, as in `runs/radixlimit-combined.log`. Run `python3 focused-stats.py runs/radixlimit-combined.log`, which prints milliseconds. The table converts to microseconds.

### Share equivalent JS identifier readers

Independent branch `perf/shared-deserializers` at `c616660c` starts from `f6bebcc9`. The generator compares the entire JS function body before minification. The readers for identifier names, references, bindings and labels have the same offsets and output. They now share one function in each variant. Each call still constructs an independent object. V8 has fewer copies to compile and can use one set of runtime feedback. The timings measure the outcome, without isolating which engine behavior caused it.

Both sides used the identical main native binary. Two runs with opposite starting orders gave these results. The paired column takes the median percentage reduction within matched passes. This limits the influence of very different host speeds across the two sessions.

| Measurement | First medians, ms | Reversed medians, ms | Pooled paired reduction | Wins |
| --- | ---: | ---: | ---: | ---: |
| Same-buffer JS decode, CPU | 555.51 → 552.62 | 669.96 → 610.10 | 2.50% | 15/24 |
| Same-buffer JS decode, elapsed | 576.92 → 568.92 | 634.30 → 619.70 | 1.05% | 16/24 |
| Full warm raw pass, CPU | 1,147.64 → 1,104.80 | 1,286.23 → 1,247.00 | 1.99% | 19/24 |
| Full warm raw pass, elapsed | 1,150.90 → 1,117.91 | 1,273.30 → 1,276.62 | 1.72% | 18/24 |
| Fresh raw pass | 1,546.64 → 1,521.51 | 1,529.17 → 1,549.46 | −0.83% | 9/20 |

This is a **warm raw-transfer CPU improvement**. The fresh comparison reversed, with six wins in the first ten pairs and three wins in the next ten. The timing evidence does not support a consistent fresh-process improvement.

The full raw digest matched. Expanding the aliases restored the exact original JS for all eight parser variants and the linter, saving 5,865 source bytes across the nine files. The linter check covered generated code equivalence only. The AST generator test, Clippy and formatting passed. All 239,753 binding tests passed with raw, lazy, range and token tests enabled, using the unchanged tokens-enabled main coverage library. See `evidence/sharedids-test.log`. An extra 160 comparisons of sync and async raw parsing matched with ranges and parent links on and off for both AST types.

Run `bash generator-trial.sh sharedids vectors`, `bash js-confirm.sh sharedids`, `python3 pool.py sharedids sharedids sharedids-reverse`, `python3 validate-readers.py vectors` and `cd bench && node ids-check.mjs head sharedids`. The static comparison uses `pristine` for main. See `runs/*sharedids*.log` and `evidence/sharedids-*.log`.

### Combining span and object-prefix serialization

`perf/compact-json-stack` at `5f5f3442` applies the type-prefix change on top of `perf/compact-json-spans` (`5c8a13e1`). The two new tests were inserted at the same location and both were retained. The stack patch includes both commits from main. Apply it once, without the separate span or type-prefix patch.

| Comparator and measured work | Comparator median, ms | Stack median, ms | Reduction | Stack wins |
| --- | ---: | ---: | ---: | ---: |
| Main, compact JSON from preparsed ASTs | 1,016.76 | 763.04 | 24.95% | 11/12 |
| Main, same with ranges | 1,177.88 | 866.29 | 26.45% | 12/12 |
| Spans, compact JSON from preparsed ASTs | 803.70 | 827.13 | −2.92% | 5/12 |
| Spans, same with ranges | 896.25 | 907.88 | −1.30% | 8/12 |
| Main, native default CPU | 1,819.04 | 1,626.32 | 10.59% | 6/6 |
| Main, native default elapsed | 1,817.46 | 1,655.45 | 8.91% | 6/6 |
| Spans, native default CPU | 1,600.72 | 1,442.10 | 9.91% | 5/8 |
| Spans, native default elapsed | 1,571.29 | 1,447.92 | 7.85% | 7/8 |

The strongest result is the improvement over main on the native path. The separate standalone comparison with the span-only parent was mixed. With ranges on, eight of twelve paired samples improved despite the slower overall median. Changes in host speed between launches are visible in the individual files. The native comparisons include parsing and serialization but exclude retrieving the N-API strings and decoding in V8. Comparing the stack against each control separately avoids adding two independent percentages.

The complete default digest and native JSON with and without ranges matched main. The 256 additional sync and async comparisons matched and all 29 ESTree tests passed. The combined ESTree conformance run left snapshots unchanged. Positive passes were 47,655/47,664 Test262, 35/39 acorn-jsx and 9,945/9,970 TypeScript. The library was 2,522,720 bytes. The standalone executable was rebuilt from the combined source. See `evidence/stack-*.log`.

The fresh default comparison used all six orders of the three versions. Medians were **11,704.32 ms main, 11,279.12 ms spans, 11,203.60 ms combined**. Stack beat main in 5/6 rounds (+2.72% paired reduction) and spans in 2/6 (-1.23% paired reduction). The native improvements are better supported than a general JS claim. Positive paired reductions mean faster.

Use `bash stack-trial.sh` with `jsonstack` checked out at the combined tip and `estbench/vectors` and `estbench/spans` built as above. Run `python3 est-stats.py runs/estree-stack.log runs/estree-stack-parent.log`, `python3 stats.py` and `BASE=spans python3 stats.py`. For the fresh results run `python3 paired-results.py stack` and `BASE=spans python3 paired-results.py stack`. The per-file timing files are in `runs/stack`.

### Follow-up and artifact checks

The most useful repeat is the same six-order default test with a fresh tag. Preserving warm batches separately from the fresh-process benchmark avoids overstating a runtime-specific win. The following run evaluates the scalar trace prototype against main.

`patches/` contains mail patches from main. Apply each independent patch to `f6bebcc9`. Stacked patches already include their prerequisites. The bundle contains the local performance refs and requires that base commit. `python3 verify-patches.py` uses a temporary Git index to apply the patches in order and compares each resulting tree with its corresponding branch tip. See `evidence/patches-verified.log`. The evidence archive includes benchmark scripts, individual timing traces, candidate hashes and unsuccessful experiments. The input corpus and compiled binaries are excluded.

## 04:30 UK experiments

### Fresh default JSON confirmation

The three-way repeat used the same binaries, all six orderings and the reverse initial order, via `ROTATE=1 python3 compare.py stack-confirm 6 json stack spans head`. The direction changed. The combined branch won only **one of six** comparisons against main, with medians of 10,809.46 ms on main and 11,144.37 ms combined. The paired median was 2.94% slower. Spans alone measured 11,190.74 ms, and the stack beat spans in three pairs.

Across both trials the combined fresh API took 11,192.17 ms against 11,344.68 ms main, six wins in 12 with a **0.11% paired reduction**. Against the span parent at 11,279.12 ms the stack won five of 12 with a 1.23% paired slowdown. The default JS result is effectively tied. The earlier native and isolated JSON improvements remain valid for those stages. Recompute with `python3 pool.py stack stack stack-confirm` and the same command prefixed by `BASE=spans`.

### Preallocate JS tokens on raw transfer

`perf/raw-token-array` at `6e62916c` is an independent patch from `f6bebcc9`. The raw header gives JS the final token count. Allocating the array once and assigning each element by index avoids repeatedly growing its backing storage. Each element still goes through the same reader. One caveat is that V8 may choose a different internal array representation. The first test measures construction. A separate test below also reads every token.

**Scope.** This test sets `rawTransfer: true` and `experimentalTokens: true` using a release library built with `--features allocator,tokens`. The benchmark's ordinary raw and default modes leave token collection disabled. This improvement applies to consumers requesting tokens. Do not substitute the following values for the published benchmark.

| All 8,662 files | Main, ms | Candidate, ms | Median reduction | Paired reduction | Wins |
| --- | ---: | ---: | ---: | ---: | ---: |
| Token conversion only, elapsed | 626.40 | 453.11 | 27.67% | 27.56% | 24/24 |
| Token conversion only, thread CPU | 600.36 | 443.55 | 26.12% | 28.12% | 23/24 |
| Fresh full raw API with tokens | 2,371.59 | 2,216.54 | 6.54% | 5.20% | 14/16 |

Fresh-process medians were 2,379.58 → 2,270.57 ms and 2,371.59 → 2,150.34 ms on reversing the starting order, seven wins in each set of eight. These use the benchmark's 128-file warmup, then consume the program body and check the total token count. The isolated comparison exports only the reader in a separate probe module and alternates on the same native buffer for each input. Two warmups precede each set of 12 measurements. The two JS builds share a verified identical native library. On a separate coverage build, all 239,753 binding tests passed with the preallocated array. See `evidence/tokenarray-test.log` and `bash js-vitest.sh tokenarray slice`.

Full token arrays matched via exact JSON string comparisons for all 15,285,009 tokens. Another 192 sync and async full-result comparisons matched across ranges, parent links and AST modes. See `evidence/tokenarray-check.log`, `evidence/tokenmain-hashes.log` and `runs/*token*.log`. Reproduce in a fresh workspace with main at `pristine`, the candidate at `slice`, then `bash tokens-trial.sh`. Use `BASE=tokenmain python3 pool.py tokenarray tokenarray-normal tokenarray-reverse normal reverse`. The direct token comparison uses `bench/token-decode.mjs`. The fresh comparison uses `bench/bench/token-pass.mjs`.

#### Traverse every token after parsing

The primary token comparison reads the token count after parsing. As a follow-up I read every token's start and end offsets and the lengths of its type and value. The resulting sum was 2,075,848,451,804 in every measured process. This models a consumer iterating over the resulting arrays. It is a different workload and the timings are kept separate.

Across eight additional fresh pairs with reversed starting order halfway through, the separate medians fell 2,860.39 → 2,704.49 ms. Within pairs the candidate was **3.11% slower** at the median and won only three times. The middle half of the paired changes ranged from −10.20% to +5.74%. This test does not establish a benefit once the application reads each token. See `bash token-walk.sh`, `bench/bench/token-walk.mjs` and `evidence/token-walk.log`.

To check whether the new array representation made the walk slower, I also timed both readers on each file's same native buffer. Conversion **including the walk** fell 781.62 → 591.88 ms across the corpus, 12/12 elapsed wins and 11/12 thread CPU wins. Within that time, the walk alone fell 129.77 → 126.06 ms with nine wins and a 1.42% paired reduction. The walk itself shows no clear penalty. These stage measurements exclude parsing and building the rest of the AST, so they do not resolve the variability in the fresh test. See `bash token-walk-decode.sh` and `evidence/token-walk-decode.log`.

### Rejected parser list buffer

`experiments/buffer-long-lists.patch` replaces the 11 optional tail slots in `collect_long_list` with the existing `BufferedVec` of inline capacity 16. The initial five elements also go into the buffer. Capacities through the first spill remain the same. The additional push and spill logic did not pay off.

| Workload | Main → trial median, ms | Candidate wins |
| --- | ---: | ---: |
| Standalone Rust parse | 386.42 → 413.02 | 4/16 |
| Native raw CPU | 578.33 → 566.85 | 8/16 |
| Fresh full raw | 1,463.27 → 1,496.40 | 4/10 |
| 256 blocks of five statements each | 0.03717 → 0.04168 | 0/32 |
| 256 calls with 16 arguments each | 0.08916 → 0.09885 | 5/32 |

The digest matched and each test order passed 720 comparisons of program, errors, comments and module records. The focused medians got worse at every size tested. Reverted. To reproduce on the version patched at `nofix`, run `bash rust-trial.sh longlists nofix`, then `python3 rust-summary.py runs/rust-longlists.log` and `python3 focused-stats.py runs/longlists-pooled.log`. The pooled file concatenates `longlists-focused.log` and `longlists-back.log`. Standalone Rust counts 163,773 statements, with four directives separate. The JS ESTree body includes the directives. Standalone runs use the existing main executable, one warmup pass and four samples per launch, in two ABBA blocks.

### Scalar fix traces

I tested the earlier prototype from `experiments/skip-scalar-traces-prototype.patch`. It adds an associated constant to the public ESTree trait. The default assumes a serializer may record a fix, and scalar implementations opt out. Wrappers propagate the constant. An object or array can then skip writing its current path component when the next value has no way to emit a RegExp or BigInt fix.

| All 8,662 files | Main → trial median, ms | Median reduction | Wins |
| --- | ---: | ---: | ---: |
| Compact serialization | 1,019.03 → 992.15 | 2.64% | 9/12 |
| Range-enabled serialization | 1,138.82 → 1,191.56 | −4.63% | 2/12 |
| Native default CPU | 1,651.76 → 1,615.62 | 2.19% | 5/6 |
| Native default elapsed | 1,644.05 → 1,643.25 | 0.05% | 5/6 |
| Fresh default JS | 12,554.42 → 11,926.59 | 5.00% | 3/6 |

Fresh JS showed a 0.91% paired reduction. The separate medians exaggerate this gain. The inconsistent results, slower range output and added public trait surface argue against keeping the change. Reverted after the default digest, byte checks in both modes and 256 additional sync/async checks passed. The optional schemars feature needed an uncached `dyn-clone` package. The string crate tests and Clippy passed with `serialize` enabled and the ESTree tests and Clippy passed with all features. See `evidence/scalar-*.log`, `bash scalar-trial.sh`, `python3 est-stats.py runs/estree-scalar.log`, `python3 stats.py` and `python3 paired-results.py scalar`.

### One-character token follow-up

8,418,824 tokens have a one-code-unit span. I tried `charAt(start)` for those tokens and retained `slice(start, end)` for the others, on top of the preallocated array. The full token and edge-case checks passed. In six fresh three-way rounds the medians were 2,417.00 ms on main, 2,311.58 ms with preallocation and 2,267.57 ms with both changes. The extra branch beat its parent in four of six fresh passes. However, isolated token CPU rose 453.92 → 487.84 ms over 24 paired passes, nine wins and an 8.29% paired slowdown. Isolated elapsed also won only nine times. This failed to establish an incremental improvement and was reverted. See `experiments/token-char.patch`, `token-char.sh`, `runs/tokenchar.log`, `BASE=tokenarray python3 pool.py tokenchar tokenchar char-normal char-reverse`.

Across all three tests involving preallocation, it beat token-enabled main in 18 of 22 fresh processes. The third test used three candidates. The primary two-way comparisons above provide a cleaner estimate.

### Rejected raw optional-field check

An eight-byte zero value in a raw optional field can be checked by OR-ing its two 32-bit halves and comparing once. The generator retained the original check for nonzero patterns. Fresh raw medians went from 1,444.00 to 1,478.98 ms and 1,524.34 to 1,537.31 ms on reversing order. Pooled paired time was **1.83% slower**, eight wins in twenty. Same-buffer decode CPU was split 12/24 and full warm raw CPU won 10/24. The raw digest matched, and the generator and all generated files were reverted. See `experiments/nullwords.patch`, `runs/*nullwords*.log` and `python3 pool.py nullwords nullwords nullwords-reverse`.

### Group ordered N-API exports directly

Independent branch `perf/napi-export-runs` at `dc514699` starts from `f6bebcc9`. This changes the default Rust-to-Node module conversion. The earlier `perf/raw-export-groups` patch changes a different converter. With a single list of local, indirect or star exports, the new path groups adjacent entries by the full statement span. It checks for strictly increasing group starts before collecting. That avoids the hash table, extra capacity for separate export statements and final sort. Mixed or disordered lists retain the original logic, since a statement can contribute to multiple lists.

A census via `cd bench && node feature-counts.mjs` found 5,577 local-only, 42 indirect-only and eight star-only files, 215 mixed files and 2,820 files with no static exports. This categorization is an estimate of eligibility. The ordering guard still applies. See `evidence/feature-counts.log`.

| Generated module, 512 names or statements | Main native, µs | Candidate, µs | Reduction | Wins |
| --- | ---: | ---: | ---: | ---: |
| Separate local statements | 348.69 | 262.11 | 24.83% | 30/32 |
| One local declaration | 202.75 | 168.72 | 16.79% | 22/32 |
| Re-exports | 376.55 | 322.39 | 14.38% | 27/32 |
| Star exports | 271.78 | 192.99 | 28.99% | 31/32 |
| Mixed fallback | 349.94 | 359.32 | −2.68% | 15/32 |

The mixed fallback measured **7.15% slower** at 2,048 names with 13/32 wins. The generated test measures native calls including serialization and module construction. Reading and freeing each result's getters happens after the timer. Each size has two sets of 16 alternating pairs in opposite starting orders. The Linux x64 binary grew 4 KiB.

| T3 comparison | First medians, ms | Reversed medians, ms | Pooled paired reduction | Wins |
| --- | ---: | ---: | ---: | ---: |
| Native default CPU | 1,761.31 → 1,636.64 | 1,701.83 → 1,620.53 | 4.02% | 10/14 |
| Native default elapsed | 1,761.65 → 1,615.56 | 1,713.11 → 1,608.31 | 3.80% | 12/14 |
| Fresh default JS | 11,427.97 → 10,995.79 | 11,078.73 → 10,952.89 | 2.74% | 8/12 |

Pooled fresh medians were 11,192.40 → 10,956.08 ms. With three wins in the last six fresh pairs and few exports per typical file, the full API effect remains uncertain. The small generated case timings do not explain the entire observed native difference. Compiler layout, allocator effects and host variation could also contribute. Prefer the results for large, single-kind export groups when deciding how much this change will help.

The default digest, both native JSON range modes and export metadata matched main. Each order passed 120 targeted sync and async checks for re-exports, invalid syntax, aliases, Unicode and mixed lists. Run `bash nativeexports-trial.sh` and `bash nativeexports-confirm.sh` with the branch at `nativeexports`. See `python3 pool.py nativeexports nativeexports nativeexports-repeat`, `python3 focused-stats.py runs/nativeexports-pooled.log`, and `evidence/nativeexports-*.log`. The pooled focused file concatenates `nativeexports-focused.log` and `nativeexports-back.log` from `runs`.

Formatting and Clippy passed. The bindings passed all 239,753 tests on the coverage build with raw, lazy, range and token tests enabled. See `evidence/nativeexports-verify-test.log` and `bash binding-test.sh nativeexports nativeexports-verify`.

### Bulk scans in quoted strings

A census of the token-enabled main build found 554,000 plain quoted tokens without a backslash. Of these, 192,226 had at least 16 source bytes inside the quotes. The lexer already switches from table checks to `memchr3` after an escape. I tried reusing that search immediately after the opening delimiter. It finds the nearest delimiter, backslash or LF, then checks for an earlier CR. The search operates on bytes, and any matched ASCII delimiter is a UTF-8 boundary.

The first version switched after 16 bytes (`experiments/quoted-prefix16.patch`). Native parsing of generated arrays containing 256-byte plain strings fell 78.10 → 55.53 µs, 31/32 wins. At 4,095 bytes it fell 49.44 → 22.59 µs, 31/32. The cost of two bulk searches was visible on shorter literals. At 16 bytes it rose 23.22 → 26.22 µs and at 32 bytes 30.05 → 31.76 µs. T3 standalone Rust rose 465.69 → 479.27 ms (8/16), native raw CPU rose 565.27 → 573.68 ms (8/16) and fresh raw elapsed fell 1,501.66 → 1,458.02 ms (5/10). These numbers motivated a longer inline prefix.

The second version on `perf/bulk-quoted-text` (`ea6dad99` from `f6bebcc9`) keeps a 64-byte prefix for the opening chunk, checked in 16-byte blocks. After escapes, the prefix remains 16 bytes. Only 15,887 plain quoted tokens reach 64 bytes, with a total of 521,347 bytes beyond the prefix. The Linux x64 native library grew 8 KiB. See `evidence/feature-counts64.log`.

| String content, bytes before quote or escape | Main, µs | Trial, µs | Median reduction | Wins |
| --- | ---: | ---: | ---: | ---: |
| Plain, 7 | 17.09 | 17.56 | −2.75% | 13/32 |
| Plain, 16 | 21.79 | 21.87 | −0.37% | 12/32 |
| Plain, 32 | 28.32 | 30.00 | −5.94% | 5/32 |
| Plain, 64 | 46.01 | 51.35 | −11.60% | 11/32 |
| Plain, 256 | 85.26 | 67.74 | 20.55% | 27/32 |
| Plain, 4,095 | 65.55 | 31.33 | 52.21% | 32/32 |
| Trailing newline escape, 256 | 137.32 | 117.89 | 14.15% | 27/32 |
| Trailing newline escape, 4,095 | 74.60 | 41.54 | 44.32% | 31/32 |

These times measure a native raw parse of an array without JS decoding. Each array has 512 entries, except the 4,095-byte case which has 32. The 64-byte literal hits the bulk search just as the delimiter appears. It pays setup costs without skipping any content. The 32-byte slowdown shows that even literals below the threshold can be affected by the new inner loop and compiler layout. Reserve this branch for tests on long literals. I would keep it out of a general-purpose stack until the short cases improve.

| All 8,662 files | Main, ms | 64-byte prefix, ms | Paired reduction | Wins |
| --- | ---: | ---: | ---: | ---: |
| Standalone Rust | 445.92 | 424.23 | 0.56% | 10/16 |
| Fresh full raw | 1,672.74 | 1,612.95 | 1.60% | 12/20 |
| Native raw CPU | 587.21 | 592.92 | -2.11% | 11/32 |
| Native raw elapsed | 603.05 | 593.76 | -0.16% | 15/32 |

The paired fresh median changed direction across runs, from 5.52% faster in the first ten pairs to 1.18% slower in the next ten. The pooled middle half spanned −9.88% to +10.28%. The fresh numbers give little reason to expect a general speedup.

Both raw and default digests matched for all 8,662 files and 80 probes. The native default JSON was byte-identical to main in both range modes, and metadata matched. Each order passed 2,016 sync and async comparisons covering both quote kinds, Unicode crossing the block boundary, escapes, CR, LF, invalid syntax, embedded NUL and EOF. Rust tests reported 143 passed and 14 ignored.

Clippy flagged the existing `inline(always)` on the expanded helper. I documented why it specializes the caller's match table with a targeted lint expectation. The final format and Clippy checks passed. The initial and final release libraries have identical executable sections. The only differences in the complete files are the 20-byte build ID and eleven line numbers in `lexer/string.rs`, all shifted by one. The timings use the original release file. See `evidence/quoted64-{text-hashes,rebuild-hashes,rebuild-diff}.log`.

Reproduce on the branch at `quoted` with `bash rust-trial.sh quoted64 quoted`, `bash quoted-confirm.sh` and `bash parser-validation.sh quoted64 quoted`. The first script warms up each standalone process once and measures four passes in each of four processes per variant. Concatenate `runs/quoted64-{focused,back}.log` into `runs/quoted64-pooled.log`, then run `python3 focused-stats.py runs/quoted64-pooled.log`, `python3 rust-summary.py runs/rust-quoted64.log` and `python3 pool.py quoted64 quoted64 quoted64-repeat`. The focused output uses milliseconds. For JSON checks use `cd bench && node check.mjs quoted64 json && node json-check.mjs head quoted64`.

Parser conformance left snapshots unchanged. Test262 passed all 47,666 positive and 4,669 negative cases. The miscellaneous suite passed 212 positive and 357 negative cases. Existing Babel and TypeScript discrepancies remain, including 1,727 of 2,835 TypeScript negatives passing. See `evidence/quoted64-coverage.log`.

### Scan leading ASCII in 32-bit words

Independent branch `perf/raw-ascii-prefix` at `aece77ac` starts from `f6bebcc9`. Raw JS readers use byte offsets from Rust. Before the first non-ASCII byte, those offsets also index the original JS string. When a file includes Unicode, the existing reader checks one byte at a time to locate the boundary. The new helper consumes at most three bytes for alignment. It reads complete words through the existing `Int32Array` view while all four high bits are clear, then finds the exact byte in the first mixed word or trailing bytes. ASCII-only files already skip this scan.

Of 8,662 T3 files, 1,278 include non-ASCII text. Their combined ASCII prefixes total 12,062,395 bytes. Just 664 files have a prefix of at least 4 KiB and account for 10,913,964 of those bytes. The effect should be concentrated in files where Unicode first occurs late.

The main raw digest matched across the corpus and 80 probes. Another 2,176 comparisons to main covered Unicode, invalid syntax, ranges, parent links, both AST flavors, sync and async calls. The generated helper was identical in all eight parser readers and the linter. An independent check used instrumented typed-array reads to verify 38,024 prefix cases with all alignments and lengths from 0 to 96. Each of the 458,494 reads stayed inside the specified region. This covers the shared linter helper only. It does not exercise the entire linter.

Formatting, Clippy and the AST tools test passed. The parser bindings passed all 239,753 tests with raw, lazy, range and token coverage enabled. The release JS comparison uses identical native libraries. Run `bash prefix-prepare.sh` with the branch at `nullwords`, then `bash prefix-trial.sh`. The harness measures repeated JS decoding of the same native buffer as well as the fresh benchmark with both orders. For validation use `bash js-tools-validate.sh asciiprefix nullwords`, `bash js-vitest.sh asciiprefix nullwords` and `cd bench && node prefix-align.mjs`. Results are in `evidence/asciiprefix-*.log` and `runs/*asciiprefix*`.

| Comment padding, bytes | Main, µs | Trial, µs | Median reduction | Wins |
| --- | ---: | ---: | ---: | ---: |
| late, 16 | 0.45 | 0.45 | 0.69% | 14/32 |
| late, 4,096 | 3.43 | 1.95 | 43.27% | 31/32 |
| late, 65,536 | 50.81 | 27.43 | 46.02% | 32/32 |
| late, 524,288 | 543.96 | 348.88 | 35.86% | 30/32 |
| early, 4,096 | 0.30 | 0.29 | 4.91% | 19/32 |
| early, 65,536 | 2.20 | 2.19 | 0.23% | 17/32 |
| early, 524,288 | 222.68 | 229.31 | -2.98% | 15/32 |
| ascii, 4,096 | 0.13 | 0.12 | 3.84% | 21/32 |
| ascii, 65,536 | 0.17 | 0.17 | 3.64% | 22/32 |
| ascii, 524,288 | 0.20 | 0.19 | 3.78% | 23/32 |

The generated case uses a block comment followed by a declaration. Late puts a Han character after the padding, early puts it first and ASCII omits it. Each measurement decodes the same raw buffer repeatedly after six warmup pairs. The table pools 16 pairs in each starting order. Microsecond values are rounded from the millisecond logs.

| T3 workload | Main, ms | Trial, ms | Paired reduction | Wins |
| --- | ---: | ---: | ---: | ---: |
| Fresh full raw | 1,811.31 | 1,563.04 | -0.19% | 6/12 |
| Same-buffer CPU | 595.93 | 635.11 | -6.98% | 5/12 |
| Same-buffer elapsed | 625.51 | 601.56 | -0.19% | 5/12 |

The separate fresh medians suggest a 13.71% reduction. The paired result is effectively even, two wins in the first six and four in the second six. Paired changes ranged from −52.61% to +50.01%. Decode CPU also regressed in this test. The evidence supports a focused win on long ASCII prefixes followed by Unicode. The untouched ASCII-only path provides a measure of timing noise, especially in the sub-microsecond cases.

I repeated same-buffer decoding on the 664 real files whose ASCII prefix was at least 4 KiB, excluding all-ASCII files. All measurements counted 31,332 statements. Elapsed medians fell 166.86 → 165.63 ms, 10/16 wins and a 3.42% paired reduction. CPU medians rose 175.77 → 183.05 ms with 8/16 wins and a 0.53% paired reduction. Most of the work in a source file is still AST construction. This subset shows a much smaller effect than the comment stress test. See `bash prefix-subset.sh`, `evidence/asciiprefix-subset.log` and `runs/batch-decode-late-*.log`.

### Priorities entering the 06:30 run

1. Combine the compact JSON stack with the N-API export grouping. Test against main and both parents to check whether the native effects survive together. Include mixed re-exports.
2. For ordinary raw parsing, compare the shared identifier readers with and without the independent keyword, cache and input-copy changes. Keep the opt-in token results separate.
3. Try preserving the original short-string loop before switching to bulk search. Reject a general-purpose combination that repeats the 32-byte and 64-byte regressions.
4. Continue comparing default getter and JS deserialization costs to native timings. Large improvements in native JSON serialization have so far had little measurable impact on full default parsing.

## 06:30 UK experiments

### Combine the default JSON and N-API improvements

`perf/json-export-stack` at `8c477a37` applies the ordered N-API export conversion from `dc514699` on top of `perf/compact-json-stack` at `5f5f3442`. Comparing all four possibilities separates the incremental effect of export grouping from the existing Rust serializer improvements.

| All 8,662 files, four-way comparisons | Control median, ms | Combined median, ms | Paired reduction | Wins |
| --- | ---: | ---: | ---: | ---: |
| Native default elapsed vs main | 1,791.69 | 1,662.07 | 7.68% | 11/12 |
| Native default elapsed vs JSON parent | 1,639.56 | 1,662.07 | 0.11% | 6/12 |
| Native default elapsed vs exports only | 1,842.62 | 1,662.07 | 7.23% | 11/12 |
| Native default CPU vs main | 1,788.96 | 1,649.41 | 6.67% | 11/12 |
| Fresh JS vs main | 11,441.27 | 11,471.94 | −0.57% | 4/8 |
| Fresh JS vs JSON parent | 11,480.25 | 11,471.94 | −1.01% | 3/8 |
| Fresh JS vs exports only | 11,860.18 | 11,471.94 | 2.13% | 6/8 |

Two processes alternated the four native bindings every 32 files in different orders, with a full warmup and six measured passes per process. A separate two-way comparison also favored the combination against main in all six elapsed pairs (1,765.55 → 1,638.64 ms). The native timer excludes getters and JS parsing of the JSON. The fresh comparison rotates and reverses the order over eight rounds so each build occupies each position twice. It includes the getters and program materialization. The middle half of the fresh paired changes vs main ranged from −3.12% to +3.96%.

The JSON parent explains most of the native benefit on T3. Adding export grouping improved large single-kind modules, including 512 local statements (339.02 → 259.37 µs, 30/32 wins) and star exports (289.93 → 236.19 µs, 25/32). The mixed fallback at 2,048 names rose 1,603.27 → 1,629.87 µs, 12/32. The combination does not establish an overall improvement to the default JS API.

The fresh digest and native JSON bytes matched main with and without ranges. The literal suite passed 256 comparisons and each export order passed 120 comparisons. Run `bash jsonexports-test.sh` with the branch in `jsonexports` and use `bash four-stats.sh jsonexports`. The focused comparison concatenates `runs/jsonexports-{focus,back}.log` into `runs/jsonexports-pooled.log` for `BASE=stack python3 focused-stats.py runs/jsonexports-pooled.log`. See `evidence/jsonexports-stats.log`.

### Keyword classifier follow-up

I screened three alternatives to `perf/keyword-edges`. One compares a central four or eight bytes for longer identifiers, one packs the length and boundary bytes into a single 64-bit key and one combines these changes. The test checked all 6,963,499 candidate words against main before measuring, including repeated occurrences. The words come from a lexical pattern that also matches strings and comments. Twenty rounds followed two warmup rounds, rotating and reversing five implementations. All returned the same checksum.

| Isolated lookup | Median, ms | Paired reduction vs edges | Wins vs edges |
| --- | ---: | ---: | ---: |
| Main | 53.71 | −36.71% | 1/20 |
| Existing edges | 38.32 | — | — |
| Fixed-size middle | 37.75 | 0.31% | 10/20 |
| Packed key | 39.25 | −1.44% | 7/20 |
| Both | 38.29 | 2.46% | 13/20 |

The previous edge comparison still beats main in 19/20 rounds. The extra complexity does not show a consistent incremental win, so I kept the earlier branch. See `bash keyword-variants.sh`, `python3 keyword-stats.py` and `runs/keyword-variants.log`.

### Combine the raw transfer changes

`perf/raw-reader-stack` (`a1aadc4f`) layers the generated identifier readers from `c616660c` on the existing `perf/combined` branch (`c3739b92`). This gives one series with keyword comparisons, refreshed cache timers, direct source writes and shared JS reader functions. The native binary matches the combined parent and keyword build byte for byte. All generated readers match the standalone shared-reader branch. This test isolates how those changes interact in one process.

| All T3 files | Control, ms | Combined, ms | Paired reduction | Wins |
| --- | ---: | ---: | ---: | ---: |
| Warm thread CPU vs main | 1,387.14 | 1,304.71 | 3.54% | 10/12 |
| Warm elapsed vs main | 1,400.08 | 1,306.32 | 3.51% | 10/12 |
| Warm CPU vs combined parent | 1,351.79 | 1,304.71 | 2.16% | 7/12 |
| Warm elapsed vs combined parent | 1,345.47 | 1,306.32 | 3.24% | 9/12 |
| Warm CPU vs shared readers only | 1,337.84 | 1,304.71 | 0.90% | 8/12 |
| Warm elapsed vs shared readers only | 1,344.64 | 1,306.32 | 1.53% | 8/12 |
| Fresh raw vs main | 1,936.94 | 2,023.12 | −6.20% | 3/8 |
| Fresh raw vs combined parent | 2,099.76 | 2,023.12 | 3.29% | 5/8 |
| Fresh raw vs shared readers only | 1,980.58 | 2,023.12 | −6.04% | 3/8 |

Warm runs interleaved all four implementations every 64 files using two different starting orders. The eight fresh rounds used rotation and reversal to put each build in each position twice. The fresh middle half against main ranged from a 16.12% slowdown to a 2.12% reduction. I would only investigate this combination further for repeated parsing in warm processes. The controls changed substantially between the warm and fresh tests. The difference between the two outcomes cannot be attributed to startup alone.

The raw digest matched, all passes returned 163,777 top-level statements, and 160 identifier plus 224 additional sync and async checks passed with ranges, optional chaining, malformed members, long chains and parent pointers. Each component has its own earlier binding test run. The combined release build was checked directly against main. See `bash rawmix-trial.sh` and `bash four-stats.sh rawmix`.

### Scan four string delimiters in one pass

`perf/simd-strings` (`c780bc48`) is an alternative to `perf/bulk-quoted-text`. Both start at `f6bebcc9`. Apply just one. The earlier experiment switched from a scalar prefix to two bulk searches. That can traverse plain text twice, with extra work for strings near the cutoff. The new scanner moves the lexer’s existing comment matchers into a shared private module. It checks each complete block against the active quote, backslash, carriage return and line feed in parallel, then takes the first matching byte. This covers the opening chunk and subsequent chunks after escapes. It keeps the escape decoder, line terminator semantics, diagnostics and comment scanner dispatch intact.

The new string loop uses the build’s baseline CPU features, avoiding a runtime feature check per string. Here this means 16 bytes with SSE2. Builds targeting AVX2 can use 32 bytes. The existing ARM, Wasm SIMD and portable integer implementations were not tested on this machine. All loads are from complete in-bounds chunks. The remainder is scanned byte by byte and only ASCII delimiters can be returned, even when a chunk boundary falls inside a UTF-8 code point.

| Array of quoted strings, native raw elapsed | Main, µs | Trial, µs | Median reduction | Wins |
| --- | ---: | ---: | ---: | ---: |
| Plain, 7 bytes | 17.84 | 19.01 | −6.54% | 14/32 |
| Plain, 16 | 22.26 | 23.30 | −4.66% | 17/32 |
| Plain, 32 | 31.86 | 28.25 | 11.35% | 28/32 |
| Plain, 64 | 40.80 | 32.60 | 20.09% | 26/32 |
| Plain, 256 | 80.07 | 50.83 | 36.52% | 32/32 |
| Plain, 4,095 | 64.59 | 34.07 | 47.25% | 31/32 |
| Trailing newline escape, 1 | 43.68 | 46.98 | −7.55% | 6/32 |
| Trailing newline escape, 64 | 74.72 | 69.01 | 7.64% | 24/32 |
| Trailing newline escape, 256 | 111.80 | 88.62 | 20.73% | 31/32 |
| Trailing newline escape, 4,095 | 66.28 | 40.74 | 38.53% | 31/32 |

Each row measures a whole array of 512 literals, except the 4,095-byte rows with 32 literals. The experiment used two opposite starting orders, two warmups and 16 alternating pairs in each order. Short escaped strings remain a concern. At one byte the paired slowdown was 5.58%.

| Full corpus | Main, ms | Trial, ms | Median reduction | Paired reduction | Wins |
| --- | ---: | ---: | ---: | ---: | ---: |
| Rust parser only, both orders | 536.79 | 449.04 | 16.35% | 7.98% | 20/32 |
| Native raw CPU | 627.99 | 634.60 | −1.05% | 3.99% | 25/32 |
| Native raw elapsed | 627.13 | 638.70 | −1.84% | 3.46% | 22/32 |
| Fresh JS raw | 1,708.59 | 1,703.17 | 0.32% | −0.37% | 10/20 |

The ratio of native medians and the median of paired changes disagree. Within the first native block CPU medians were 608.63 → 608.53 ms, then 654.26 → 651.50 ms in reverse order. Paired reductions were 2.07% and 5.92%. Fresh raw pairs went from 7/10 wins in the first order to 3/10 in the second. The pooled fresh middle half spanned a 6.50% slowdown to an 8.73% reduction. Use the isolated string results to assess this branch. The fresh run offers no clear evidence of a general improvement.

The raw and default AST digests and both modes of native JSON bytes matched main. Each order passed 2,016 sync and async cases at quote, line termination, escape, multibyte and error boundaries. Another 16,384 seeded comparisons exercised malformed literals, comments, embedded zeroes, Unicode escapes, EOF, JSX and both transfer routes. Reproduce with `bash simdquotes-trial.sh` and `bash simd-extra.sh` after building the prior `quoted64` experiment.

Rust-only medians fell 433.75 → 404.45 ms in the first block and 576.51 → 554.56 ms in the second block with reversed order. The two very different timing regimes inflate the pooled ratio of medians. The individual block reductions of 6.76% and 3.81% are more representative. The 32 measurements come from eight process pairs with four measured passes each, so they are not 32 independent launches.

Against the earlier 64-byte prefix implementation directly, the new scanner took 52.52 → 37.58 µs for 64-byte strings (28/32 wins) and 75.54 → 57.46 µs for 256-byte strings (27/32). For very long strings the prior version remained competitive. At 4,095 bytes the new median was 3.03% higher for plain strings and 6.84% higher with the trailing newline escape. See `evidence/simd-versus-bulk.log` and `evidence/simd-versus-baseline.log`.

`bash parser-validation.sh simdquotes simdquotes` passed formatting and all-feature Clippy. The unfiltered parser test run passed 143 tests with 14 ignored by the suite. Parser conformance left all checked-in snapshots unchanged. Test262 passed all 47,666 positive and 4,669 negative tests. The existing Babel (2,357/2,383 positive, 1,934/1,953 negative) and TypeScript (10,048/10,066 positive, 1,727/2,835 negative) gaps remained. The conformance summary matched the previous scanner exactly.

### Emit compact identifiers in one operation

`perf/compact-identifiers` (`89513f06`) starts independently at `f6bebcc9`. The AST generator recognizes four leaf types that all serialize to ESTree `Identifier`. They are names, references, binding identifiers and labels. Their TypeScript decorators, optional flag and type annotation are constant on this path. Parameter wrappers with their own annotations keep their existing serializers.

I added a default, hidden method on the serializer trait. Its default reports that it did no work. Only the built-in compact writer uses this optimization. It formats the two offsets once, reuses their digits for ranges and combines the literal field names, already JSON-safe identifier and offsets into one buffer reservation. There is no possible descendant needing a BigInt or RegExp fix, so entering and leaving the fix path would be redundant. Pretty printers, field flattening and other serializer implementations still get the original field-by-field traversal. The generator checks the type rename, field order and converter names, and will fail if those assumptions change. The additional public trait method and the schema-specific code are the maintenance costs.

| Serialize all preparsed T3 files | Main, ms | Trial, ms | Median reduction | Paired reduction | Wins |
| --- | ---: | ---: | ---: | ---: | ---: |
| Compact | 1,010.65 | 927.42 | 8.24% | 9.76% | 10/12 |
| Compact with ranges | 1,201.06 | 1,068.84 | 11.01% | 9.54% | 12/12 |

The JSON bytes matched for 8,662 files with and without ranges (1,251,033,389 and 1,498,854,290 bytes respectively). The default digest covered the corpus and 80 probes. Another 256 literal checks passed. The new Rust unit test compares output against field-by-field serialization for both AST modes and both range settings. It also checks the maximum offset, a Unicode name and that declining to specialize leaves the pretty writer untouched. Initial test code moved a wrapper before reusing it. I corrected the test, linked the shared formatter in the worktree and reran generation and tests.

For arrays of 4,096 property reads, the median synchronous native call fell from 0.743 to 0.607 ms with the JS AST, 0.808 to 0.589 ms with the TS AST and 1.085 to 0.745 ms with the TS AST and ranges. The candidate won 30, 32 and 31 of 32 pairs respectively. Numeric arrays without identifiers rose from 0.491 to 0.501 ms, only 15/32 wins. Another 240 sync and async checks across JS and TS ASTs, ranges, semantic errors, escapes, Unicode and malformed input matched main in both run orders. Run `bash ident-json.sh` in a clean experiment directory and `python3 focused-stats.py runs/identjson-pooled.log` for the breakdown. The native timers stop before reading the program string.

| Full T3 comparison to clean main | Main, ms | Trial, ms | Median reduction | Paired reduction | Wins |
| --- | ---: | ---: | ---: | ---: | ---: |
| Native binding, thread CPU | 1,943.86 | 1,717.62 | 11.64% | 7.16% | 10/12 |
| Native binding, elapsed | 1,929.23 | 1,702.59 | 11.75% | 6.07% | 10/12 |
| Fresh default JS, elapsed | 13,071.54 | 12,320.22 | 5.75% | 5.75% | 6/8 |

Fresh pairs ranged from an 18.01% slowdown to a 13.07% reduction. The middle half ranged from a 0.58% slowdown to a 10.37% reduction. The direct serialization improvement is much more credible than the size of the JS gain. Recompute with `python3 pool.py identjson identjson identjson-back` and `python3 paired-spread.py json head identjson identjson`. The latter uses only the eight alternating full JS pairs. The reverse label contributes extra native data.

After timing, I tightened the guard for third-party formatters. Setting `IS_COMPACT` alone does not prove that all callbacks are empty. A new default-false `CAN_SKIP_CALLBACKS` constant lets only the built-in compact formatter skip them unless a custom formatter explicitly opts in. The test includes a custom compact formatter with a callback. I rebuilt both the standalone program and the Node binding, then compared SHA-256 of their executable `.text` sections. Each matched its timed counterpart exactly. The guarded build repeated the native byte checks, digest and literal suite. See `bash ident-guard.sh` and `evidence/identguard-text.log`. The timed label is `identjson`, the final guarded build is `identguard`.

The earlier typed object and span branches assume all compact formatters have no-op callbacks for the relevant fields. This is true for the Oxc built-in formatter. Downstream formatters with callbacks should avoid those older branches until they gain the same safeguard. A prepared combined prototype in `experiments/identstack-prototype.patch` includes guards at all three sites and needs regeneration and measurement.

Rustfmt and all-feature Clippy passed for the writer and generator. All 28 ESTree tests, one generator test and 12 AST tests passed (18 AST tests ignored). Regenerating the derived implementation reproduced its SHA-256. The guarded Node release ran another 179,603 raw transfer tests with range, parent and lazy coverage, passing all of them. The optional token feature was off in this measured binary. Run `bash ident-json-validation.sh`, then the release checks below followed by `bash release-raw.sh lower identguard`.

ESTree conformance produced no snapshot diff. The pass counts matched the earlier JSON stack, with 47,655/47,664 for Test262, 35/39 for Acorn JSX and 9,945/9,970 for TypeScript. These are existing baseline gaps.

### Reject external program strings because of peak memory

I tested an opt-in `external-json` feature targeting native Node-API 10 builds. JSON at least 4,096 bytes long with only ASCII bytes has the same representation as a one-byte JavaScript string. NAPI-RS can give that allocation to V8 and free it via a finalizer, with a runtime version check and ordinary UTF-8 copies for ineligible strings. The VM can also choose to copy the bytes itself. In the default T3 corpus, 7,060 files qualified, covering 859,659,812 of 1,250,973,422 UTF-16 code units (68.72%).

The important drawback is when the native allocation gets released. An errors-only caller can parse synchronously for a long time without returning to the event loop. Two consecutive corpus passes per fresh process, in an ABBA sequence, raised median peak RSS from 882 to 1,533 MiB (**+74%**). Median RSS at the end of pass two was 449 → 851 MiB. After four explicit collections with event-loop turns, RSS was still 384 → 495 MiB. This is a high-water and retention problem in this workload. It does not establish a permanent leak. With two processes per build, the memory figures are indicative.

In isolation the getter was faster. Alternating batches of 32 files in both starting orders over eight measured passes reduced median elapsed time from 1,508.83 to 990.21 ms (31.42% paired reduction, 7/8 wins). Getter thread CPU went from 1,484.11 to 1,001.78 ms (30.14% paired, 7/8). These measurements exclude producing the parse result and parsing the JSON into a JS object. They include GC that occurs while taking the strings.

The default digest, both native JSON modes and 96 Unicode and boundary checks matched. The GC stress test held 202 results, checked delayed reads, verified that a second take returns the empty string and passed 84 sync and async boundary cases. The first build attempt used a quoted identifier in the N-API attribute and failed macro expansion. Using an identifier fixed the build. Clippy flagged missing error documentation on the experimental getter. The optional feature is not enabled by default and was tested only on Node 24. I saved the rejected trial in `experiments/external-json.patch`. Reproduce with `bash external-trial.sh`, `python3 external-stats.py` and `python3 pool.py extjson extjson extjson-back`.

Six fresh default pairs took 13,983.83 → 12,910.82 ms (5.33% paired reduction, 4/6 wins) with median peak RSS 850 → 1,132 MiB (**+33%**). The cost therefore also shows up in ordinary AST consumption. I kept this as a separate opt-in experiment on `perf/external-json` (`98d98008`) because the getter win is measurable. **Do not enable it for general use.** The measured source is in the experiment patch, and the commit adds documentation to address the Clippy warning. The performance run used `--features allocator,external-json`. The normal build was checked with `cargo check`, and the optional branch requires full binding tests and more runtime coverage before any reconsideration.

After adding the documentation, `bash extjson-final.sh` passed formatting and all-feature Clippy. Only the initial measured build has runtime results.

### Release checks for this iteration

`bash release-smoke.sh extjson extjson jsonexports jsonexports rawmix rawmix lower identguard simdquotes simdquotes` ran the parse, package import, visitor, lazy deserialization and wrapper suites against each exact release binary. All five passed 320 tests per build. The optional CodSpeed plugin was missing from the local test tooling. Its CI-only import warned during config loading and did not prevent Vitest from running. These were direct release API checks. The large raw fixture suite is reported separately. No timed benchmark ran alongside a build or test suite.

### Queue asynchronous raw parses in arrival order

`perf/async-raw-queue` (`ff35a629`) targets `parse` calls that outnumber the CPUs available for raw transfer. It has no effect on the benchmark’s synchronous path. The current queue removes the oldest waiting promise resolver with `shift()`. Moving the remaining array elements becomes expensive on long queues. I used two arrays. New waiters go into the first. When the second is empty, reverse the first once and swap the arrays. Popping the second array now serves the oldest request, and new arrivals cannot overtake the current batch. The original slot accounting stays intact. Each resolver is pushed, reversed and popped at most once.

The test submits an entire corpus at once with `Promise.all` in a fresh process per full pass. It uses the same native release binary on both sides, warms 128 calls, collects garbage and times all results through extraction of body lengths. Each process checks zero errors and all 163,777 top-level statements for T3. A second workload uses 32,768 small declarations and checks the literal value of each returned AST against its file number. The two workloads measure throughput under a backlog. They do not model sequential calls.

| Fresh async raw, 16 pairs | Main, ms | Queue, ms | Median reduction | Paired reduction | Wins |
| --- | ---: | ---: | ---: | ---: | ---: |
| 8,662 T3 files | 2,592.70 | 2,567.59 | 0.97% | 3.50% | 11/16 |
| 32,768 small declarations | 1,586.68 | 684.54 | 56.86% | 51.12% | 15/16 |

The paired reductions were 4.52% then 0.95% on T3 and 52.93% then 50.12% on small inputs with the opposite starting order. The clearest evidence is for applications submitting tens of thousands of small asynchronous jobs. The synchronous parser has no reason to get faster from this change. All 320 additional release smoke tests passed.

On one CPU the native queue used one buffer and completed 2,524 requests in exact submission order, including 1,500 new requests submitted while draining earlier work. Both builds passed 2,097 extra asynchronous comparisons to synchronous results. The full sync raw digest matched, as did 160 identifier checks. Reproduce with `bash async-fifo.sh`, then `bash release-smoke.sh fifo fifo` and `bash async-confirm.sh`. The formatter wanted to change the location of a concatenation operator in an unrelated error message on main, so I kept that line intact.

## 07:30 UK experiments

### SSE2 identifier scan for long names

`perf/simd-identifier-scan` (`eaf52757`) is an independent experiment on main. The lexer classifies 16 continuation bytes at a time on x86-64 with SSE2, using the first byte outside the ASCII identifier set as the stopping point. An OR with 0x20 handles letter case. Wrapping additions map each valid range to the bottom of the signed byte range, so one signed comparison suffices for letters and one for digits. Exact comparisons handle `_` and `$`. The mask locates the first byte for the existing escape, Unicode or delimiter logic. Complete chunks are required for every unaligned load, position updates cross only ASCII bytes and the scalar scanner handles the tail. Other architectures retain the scalar path and were not tested.

| 8,662 files | Main median, ms | Trial median, ms | Paired reduction | Wins |
| --- | ---: | ---: | ---: | ---: |
| Rust only | 559.00 | 482.62 | 6.87% | 20/32 |
| Native raw, thread CPU | 666.21 | 656.83 | 1.58% | 20/32 |
| Native raw, elapsed | 675.47 | 652.97 | 3.16% | 23/32 |
| Fresh raw JS | 1,957.22 | 2,028.35 | −1.23% | 9/20 |

The pure Rust harness uses a reset arena, no identifier hashes and the original Rust file settings, counting 163,773 statements compared with 163,777 in the JS loop. It runs eight launches per build in two ABBA and two BAAB blocks with four measured passes after one warmup. The two halves showed 0.73% and 8.20% paired reductions. They share process effects within a launch, so the 13.67% reduction between pooled medians overstates confidence in the effect size. The native raw harness stops before decoding. Two orders of 16 passes each alternate implementations every 64 files. Fresh runs use two orders of ten pairs. The interquartile range of fresh paired reductions was −13.90% to 3.87%.

| Identifier arrays, native parse and transfer | Count | Main median, µs | Trial median, µs | Change between medians | Wins |
| --- | ---: | ---: | ---: | ---: | ---: |
| 2 bytes | 1,024 | 23.11 | 26.96 | 16.66% slower | 7/32 |
| 8 bytes | 1,024 | 30.16 | 31.24 | 3.58% slower | 14/32 |
| 32 bytes | 1,024 | 51.28 | 49.21 | 4.04% faster | 20/32 |
| 64 bytes | 1,024 | 63.60 | 55.02 | 13.49% faster | 25/32 |
| 256 bytes | 512 | 76.86 | 53.79 | 30.02% faster | 30/32 |
| 4,095 bytes | 32 | 64.55 | 42.19 | 34.63% faster | 27/32 |
| Mixed | 1,024 | 39.50 | 43.66 | 10.54% slower | 9/32 |

I would keep this branch separate. Short names rarely amortize the setup cost. A future test could screen the initial bytes with scalar checks before switching to SSE2.

The exact mask function matched a scalar oracle on all byte values in each of 16 lanes against four backgrounds and a million pseudorandom vectors, covering 16,262,144 lanes. Full raw and JSON digests matched. The 10,810 differential checks include escapes, EOF, Unicode boundaries, private names, JSX and keywords. On 102 malformed cases the upstream JSON program getter already raises a SyntaxError, including `<A \u{1f410}/>`. These matched on the error text and underlying native program bytes and are counted separately from successful reads. The lexer change leaves this upstream issue unresolved. Reproduce using `bash idscan-trial.sh` and `bash parser-validation.sh idscan idscan`. See `evidence/idscan-{mask,edges,focus,stats}.log`.

A test added after timing checks each byte in every lane against the actual lexer table.
Formatting, all-target all-feature parser Clippy and the unfiltered parser suite passed with 129 unit and 15 further passes, 14 ignored. Test262 passed 47,666 positives and 4,669 negatives. The complete parser conformance summary matched the previous string-scanner run, including existing Babel and TypeScript failures, and no tracked snapshots changed. All 320 release API tests passed.


### Combine compact identifier, object and span writers

`perf/identifier-json-stack` (`a8e5970d`) adds the identifier specialization from `89513f06` to `perf/compact-json-stack` at `5f5f3442`. The parent already formats a span in one reservation and writes the object prefix with its type. Common identifier leaves can now write all fields together. They reuse the offset digits for ranges and have no nested literal fixes. The generator still checks the identifier schema and the generic paths remain available for flattened, annotated or custom serialization.

All three shortcuts require the formatter to explicitly allow skipping its callbacks. This resolves the custom-formatter limitation of the earlier stack. The additional regression test gives a compact formatter visible first-element and field-value callbacks and checks the serialized bytes. This test-only addition followed the timed build.

| Preparsed input, 12 passes in each comparison | Control median, ms | Stack median, ms | Median reduction | Paired reduction | Wins |
| --- | ---: | ---: | ---: | ---: | ---: |
| Compact vs main | 1,276.58 | 844.75 | 33.83% | 32.75% | 12/12 |
| With ranges vs main | 1,430.23 | 1,029.99 | 27.98% | 29.65% | 12/12 |
| Compact vs parent | 847.69 | 844.57 | 0.37% | −0.41% | 5/12 |
| With ranges vs parent | 1,207.87 | 918.68 | 23.94% | 21.82% | 11/12 |

The 12 measured passes per build came from four launches with three passes each, after one warm-up per launch. Main used two ABBA rounds. The parent comparison used ABBA followed by BAAB with the new stack first. The main and parent numbers come from separate comparisons. Ordinary compact output was effectively tied against the parent. Ranged output gives the strongest reason to add the identifier shortcut.

The default digest matched, as did every native program string, including fixes, on 8,662 files (1,251,033,389 bytes without ranges and 1,498,854,290 with them). The literal suite passed 256 checks. Each of two orders passed 240 identifier checks covering sync and async calls, escapes, Unicode, syntax errors, ranges and both AST modes. A preliminary two-way native pass against main measured 2,052.26 → 1,699.50 ms elapsed (15.59% paired reduction, 6/6 wins). The four-way run below separates the contribution of each component.

| Four-way T3 comparison | Control median, ms | New stack median, ms | Paired reduction | Wins |
| --- | ---: | ---: | ---: | ---: |
| Native CPU vs main | 2,001.37 | 1,772.78 | 10.02% | 10/12 |
| Native CPU vs parent | 1,899.01 | 1,772.78 | 4.37% | 9/12 |
| Native CPU vs standalone identifiers | 1,968.32 | 1,772.78 | 8.53% | 10/12 |
| Native elapsed vs main | 2,016.71 | 1,797.16 | 9.64% | 10/12 |
| Native elapsed vs parent | 1,875.96 | 1,797.16 | 2.28% | 7/12 |
| Native elapsed vs standalone identifiers | 1,952.83 | 1,797.16 | 7.47% | 9/12 |
| Fresh JS vs main | 14,598.42 | 13,850.74 | 1.42% | 4/8 |
| Fresh JS vs parent | 13,796.30 | 13,850.74 | −1.72% | 3/8 |
| Fresh JS vs standalone identifiers | 14,613.35 | 13,850.74 | 1.33% | 5/8 |

Native passes alternated the four implementations every 32 files. The timer stopped before the getters were read and before decoding the JS AST. The older identifier-only binary used as a control has the same executable code as the custom-callback guarded build, as verified in `evidence/identguard-text.log`. In 32 pairs of arrays with 4,096 property reads, the TS elapsed median improved from 0.702 to 0.569 ms against the JSON parent (25 wins). With ranges the median fell 0.781 → 0.683 ms (24 wins). The numeric-only control rose 0.395 → 0.398 ms (13 wins).

For independent reproduction, use `experiments/identstack-tested.patch` against `5f5f3442` in a new worktree named `identstack`. Run `bash identstack-trial.sh`, `python3 eststack-stats.py` and `bash identstack-validation.sh` with the earlier builds available. For the complete Git series from main use the named stack patch instead. Fresh runs rotated and reversed all four builds, twice in each position.

The 5.12% reduction between fresh medians against main shrinks to 1.42% when comparing matched pairs and the candidate won only half. The middle half of paired outcomes spans a 3.27% slowdown to an 8.69% reduction. The median across passes of the individual file completion intervals fell 0.536 → 0.512 ms at p50 and 5.281 → 5.068 ms at p95, while p99 stayed close to 19.98 ms. These intervals include GC and process interruptions. See `python3 file-latency.py json head identstack identstack`. I would prioritize the ranged serializer for native consumers and avoid predicting an end-to-end JS win from the writer measurements.

The guarded stack passed formatting, Clippy on all targets and features of the serializer and generator, 31 ESTree tests, one generator test and 12 AST tests (18 ignored), and 320 release parser API tests. Regenerating the ESTree serializer reproduced its hash.
The ESTree conformance summary matched the standalone identifier run. Test262 passed 47,655/47,664 positives, Acorn JSX 35/39 and TypeScript 9,945/9,970. No tracked snapshot changes were observed.

### Bound N-API input buffers using the JS string length

`perf/napi-utf16-bound` (`85a067e0`) starts on main. The default binding needs a UTF-8 buffer for the source. Asking for its precise byte length can scan the string before copying it. V8 already knows the UTF-16 length. For up to 65,536 code units the new path uses that length times three, which covers BMP characters, replacement characters for lone surrogates and four-byte encodings of pairs. It keeps the trailing padding, passes the actual written byte count to the parser and still asks for the exact UTF-8 length above the threshold. Raw transfer has a different input path.

| Native synchronous input | Code units | Main median, µs | Trial median, µs | Paired reduction | Wins |
| --- | ---: | ---: | ---: | ---: | ---: |
| ASCII comment | 128 | 3.37 | 3.37 | 1.65% | 18/32 |
| ASCII comment | 2,048 | 5.32 | 4.86 | 12.41% | 24/32 |
| ASCII comment | 16,384 | 16.11 | 9.33 | 40.69% | 32/32 |
| ASCII comment | 65,536 | 57.27 | 28.24 | 48.37% | 32/32 |
| ASCII comment ending with π | 65,536 | 140.26 | 96.45 | 34.10% | 29/32 |
| Comment filled with 漢 | 65,536 | 569.50 | 491.24 | 16.25% | 21/32 |
| Spaces | 65,536 | 62.79 | 43.11 | 35.34% | 30/32 |
| ASCII comment | 131,072 | 98.33 | 103.89 | −8.94% | 14/32 |

These are times per call for two orders of 16 measured rounds after three warmups, with getters checked outside the timing window. Comment and whitespace inputs concentrate cost on source handling. Above the limit the extra length query buys nothing. Across T3 with alternating batches of 32 files in two launch orders, native CPU took 2,021.28 → 1,955.30 ms (1.65% paired improvement, 7/12 wins). Native elapsed took 1,992.53 → 1,964.63 ms (0.20% paired improvement, 6/12 wins). This does not establish a general parser win.

All native program bytes, comments and module metadata matched main with and without ranges. The default digest, 96 Unicode probes and 287 boundary comparisons per order passed. The boundary suite covers embedded NUL, malformed surrogate pairs, the size cutoff, inputs up to 1 Mi code units, invalid argument types and both sync and async parses. After timing I added public API regression tests for an identifier consisting of three-byte characters on either side of the cutoff and at it. The Rust type is shared with minify and transform packages, which were not exercised in this parser experiment.

**Keep this experiment out of the default build.** The six fresh default pairs took 13,383.32 → 15,192.15 ms, 13.52% slower between medians and 7.24% slower paired. The candidate won only once. The middle half of paired outcomes ranged from 18.81% slower to 1.09% slower. A faster source copy matters little when JS decoding dominates and the extra reservation can change allocator behavior. This timing comparison alone cannot attribute the regression to memory use.

| Inputs queued behind one blocked worker | Main RSS growth, MiB | Trial RSS growth, MiB |
| --- | ---: | ---: |
| 512 × 16,384 ASCII units | 10.23 | 30.24 |
| 512 × 65,536 ASCII units | 64.27 | 128.27 |
| 512 × 65,537 ASCII units | 64.31 | 64.34 |

The median peak RSS across normal fresh runs increased from 859.48 to 862.10 MiB. The impact was clearer with outstanding requests. I temporarily held the sole libuv worker using a local named pipe, enqueued 512 async parses, measured the increase in Linux process RSS from before submission, released the worker and verified all resulting ASTs. There were four fresh processes per version per size in repeated ABBA order. Reserving three bytes per code unit adds at most 128 KiB to the requested source size, before arena rounding. Of 8,662 files, 8,469 fell under or at the threshold. They contain 64,356,083 UTF-8 bytes and would request 192,981,735 bytes in total. This sum is across files and does not represent peak usage. Median unused reservation was 7,664 bytes per eligible file, p95 was 57,596. I would first look for a way to reuse existing allocation slack with no increase to the requested size.

Run `bash sourcebound-trial.sh`, `bash sourcebound-memory.sh` and `bash sourcebound-validation.sh` on Linux. The memory probe requires a single libuv worker per process and permission to create a temporary FIFO. See `evidence/sourcebound-{focus,stats,census,memory}.log`, `runs/sourcebound-queue.log` and `bench/sourcebound-memory.mjs`.

Formatting and all-feature all-target Clippy passed for both binding crates. Oxfmt passed for the new tests. Neither binding crate has an enabled Rust unit suite, so behavior was exercised through the release API, including 323 passing parser checks.

### Specialize two common raw JS expression reads

`perf/raw-member-dispatch` (`ee8d46c5`) is independent of other branches. The T3 AST census found 806,071 plain identifier objects across 1,017,775 noncomputed member expressions with an identifier property (79%). Of 794,028 calls, 516,751 (65%) used a noncomputed member with an identifier property as their callee. A chain like `store.user()` can avoid entering the large expression switch twice.

The generator tests the tag directly at those two fields. On a match it calls the existing identifier or member reader for that variant. Otherwise it uses the unchanged expression reader, which includes computed properties, private names, calls and nested expressions. Tags and pointer offsets come from the schema. The change leaves evaluation order, node creation, ranges, TS fields, parent setup and fallback handling to the existing readers. It affects eight eager parser readers and the generated reader used by the linter. Both parser builds used the exact same upstream release library.

| Initial two orders, 8,662 files | Main median, ms | Trial median, ms | Paired reduction | Wins |
| --- | ---: | ---: | ---: | ---: |
| JS decode, thread CPU | 769.55 | 692.04 | 5.60% | 14/16 |
| JS decode, elapsed | 739.12 | 715.20 | 2.46% | 13/16 |
| Warm raw, thread CPU | 1,497.13 | 1,458.09 | 3.39% | 11/16 |
| Warm raw, elapsed | 1,509.22 | 1,472.77 | 1.68% | 12/16 |
| Fresh raw, elapsed | 2,115.27 | 1,846.47 | 9.29% | 11/12 |

The decode harness measures two JS readers on the same native buffer, alternating the first reader after every file. The warm raw harness includes the parser and transfer and changes order every 64 files. The first six fresh pairs reduced elapsed time by 11.80% paired (5/6 wins), then 7.69% in the reverse sequence (6/6). Those two runs prompted an additional confirmation.

A further 12 fresh pairs split evenly. Main took 1,811.47 ms against 1,912.70 ms for the candidate, a 5.59% regression between medians despite a 0.70% paired improvement. The peak RSS medians in this round were 279.84 and 279.88 MiB respectively, recorded at process exit. No RSS hook was used for the initial set.

Across all 24 pairs the medians were 1,942.80 → 1,881.70 ms (3.14% reduction), with a paired reduction of 7.22% and 17 wins. The middle half of paired reductions ranged from −2.28% to 13.44%. Per-file completion intervals fell 0.0672 → 0.0663 ms at p50, 0.741 → 0.708 ms at p95 and 2.296 → 2.263 ms at p99, measured as medians across the 24 per-pass quantiles. These figures include GC pauses. I would use the decode CPU result as primary evidence.

| 4,096 statements, decode only | Main median, ms | New median, ms | Paired reduction | Wins |
| --- | ---: | ---: | ---: | ---: |
| `foo.bar;` | 0.708 | 0.647 | 14.30% | 30/48 |
| `foo.bar();` | 0.709 | 0.565 | 20.71% | 35/48 |
| `foo.bar().baz().qux;` | 1.533 | 1.415 | 3.68% | 27/48 |
| `foo[bar]();` | 0.612 | 0.649 | −2.63% | 24/48 |
| `foo();` | 0.359 | 0.358 | 7.80% | 25/48 |

Both orders used the same TS buffer per case for the two readers, ten warmups and 24 measured rounds apiece. The computed case pays for the tag test without using the shortcut. Its median rose 6.16%, but wins split evenly. The full raw digest matched and 224 dispatch and 160 identifier probes passed. For the named harness use `bash member-trial.sh`, `bash member-confirm.sh` and `bash member-validate.sh` with the generator change in `nofix` on main. See `evidence/member-{pooled,focused,latency,confirm}.log` and `experiments/member-tested.patch`.

Generator formatting, Clippy and the generator test passed. Repeated generation matched the hashes of all nine files. The release binding passed 320 parser API tests. For the Oxlint reader I loaded the two generated modules without their three plug-in imports and used the same native TS program buffer for both. `cd bench && node member-lint.mjs oxc nofix` checked key order, payloads, sharing and parent links on 11,651,518 nodes across the 8,662 files. This checks reader output in isolation. It excludes the plug-in getters for location, comments and tokens. See `evidence/member-lint.log`.

The full test run passed 239,753 checks across six files using `bash js-vitest.sh member nofix`. This pairs the candidate JS with the upstream coverage library with token support, enabling raw, raw range, raw token and lazy tests. The local test runner warned about a missing CI-only CodSpeed plug-in, which is disabled for this run.

#### Repeat with the current public option

The T3 benchmark uses the deprecated `experimentalRawTransfer` spelling. I repeated the fresh comparison with `rawTransfer` and no RSS hook. The new copies of the local adapters differ only in that option key and the adapter import. `bash member-current.sh` verifies this with a diff before running.

Sixteen fresh pairs split 8/16. Medians were 2,180.20 → 2,200.05 ms, with a 1.10% paired slowdown. The middle half of paired changes ranged from a 12.12% slowdown to a 17.33% improvement. Median file intervals were essentially unchanged at 0.0683 ms. The p95 rose 0.756 → 0.789 ms and p99 rose 2.364 → 2.694 ms. This later run makes a fresh-process improvement uncertain. The two sets were measured at different times, so they cannot attribute the discrepancy to the option spelling.

A further 16 decode-only rounds alternated both readers on the same buffers in opposite launch orders, independently of the public option. CPU medians rose 713.56 → 755.04 ms (1.57% paired reduction, 8/16 wins) and elapsed rose 717.47 → 728.45 ms (0.44% paired slowdown, 7/16). Across all 32 measured decode passes the CPU median fell 746.64 → 709.24 ms (3.87% paired reduction, 22/32 wins) and elapsed fell 730.21 → 721.51 ms (1.84% paired reduction, 20/32). The gain was much stronger in the initial trial. See `evidence/currentmember-{fresh,latency,stats,pooled-decode}.log`.

The last comparison repeated warm raw parsing including JS decoding. `bash member-warm.sh` measured 16 passes split between two launch orders. Elapsed was 1,435.19 → 1,420.68 ms (1.17% paired reduction, 9/16 wins), CPU was 1,411.19 → 1,417.39 ms (0.12% paired slowdown, 7/16 wins). Combining the 32 warm raw passes gives 1,496.42 → 1,452.31 ms elapsed (1.62% paired reduction, 21/32 wins) and 1,485.89 → 1,432.56 ms CPU (1.53% paired reduction, 18/32 wins). The strongest case remains workloads rich in method calls. See `evidence/warmmember-stats.log` and `evidence/warmmember-pooled.log`.

### Test the member reader together with Rust keyword classification

I applied the member reader patch to `perf/keyword-edges` (`71c87188`). The exact JS diff was identical on main and this parent. I paired the already built Rust libraries with the two JS readers, using matching SHA-256 values to check which native code each process loaded. The program and metadata digest matched, as did 224 dispatch and 160 identifier probes. See `evidence/keymembers-hashes.log`, `experiments/keymembers-tested.patch` and `bash keymembers-trial.sh`.

Warm comparisons alternated all four builds every 64 files in two launch orders, each with four measured passes after two full warmups. Fresh comparisons rotated all four launch positions in both directions. Every row uses the same combined observations.

| Combined raw vs control | Control median, ms | Combined median, ms | Paired reduction | Wins |
| --- | ---: | ---: | ---: | ---: |
| Warm elapsed vs main | 1,416.93 | 1,425.87 | −0.32% | 4/8 |
| Warm elapsed vs JS reader alone | 1,498.73 | 1,425.87 | 1.53% | 5/8 |
| Warm elapsed vs Rust keywords alone | 1,440.22 | 1,425.87 | −0.27% | 4/8 |
| Fresh vs main | 1,824.50 | 1,917.62 | −4.52% | 3/8 |
| Fresh vs JS reader alone | 1,825.74 | 1,917.62 | −4.11% | 3/8 |
| Fresh vs Rust keywords alone | 1,938.42 | 1,917.62 | −0.14% | 4/8 |

The combination had little effect relative to the keyword branch and lost five fresh rounds to the JS reader alone. I saved the tested diff and timing logs and did not promote the combination to another patch series. The combined release also passed 320 API tests.

### Sensitivity to launch order

Each fresh pair compares a control and a candidate in the same round. To reduce the influence of always launching one version first, I also grouped adjacent rounds with opposite launch order. For each two-round block I compared the sum of the candidate times with the sum of the control times. `python3 ordered-blocks.py` verifies launch order, all 8,662 timestamps, file counts, lack of failures and 163,777 statements for every pass in these sets. Results are in `evidence/ordered-blocks.log`. The grouping reuses the same runs. It measures sensitivity to launch order without adding observations.

| Candidate and control | Two-round blocks won | Median reduction per block | Range |
| --- | ---: | ---: | ---: |
| Raw member reader vs main, initial | 6/6 | 10.36% | 2.51% to 18.05% |
| Raw member reader vs main, confirmation | 3/6 | 2.90% | −23.52% to 13.02% |
| Raw member reader vs main, pooled | 9/12 | 6.98% | −23.52% to 18.05% |
| Raw member reader vs main, current option | 5/8 | 2.17% | −32.95% to 24.10% |
| Guarded JSON stack vs main | 3/4 | 4.50% | −0.90% to 10.86% |
| Guarded JSON stack vs compact stack | 2/4 | −2.12% | −7.31% to 18.12% |
| SIMD identifiers vs main | 4/10 | −3.12% | −20.48% to 12.46% |
| Bounded UTF-8 buffer vs main | 1/3 | −14.44% | −16.93% to 5.09% |
| Raw member reader plus keywords vs main | 2/4 | −3.50% | −11.73% to 8.62% |

The JS reader is still promising, with a smaller confirmation result. The other runs reinforce the case for reporting stage-specific gains separately from fresh JS totals. The short series and broad search across many variants make individual winners susceptible to noise.

### Replaying the measurements

The [replay guide](REPLAY.md) in the evidence archive gives a clean release build and comparison sequence for any named series. I verified that the archived corpus list matches all 8,662 paths at the recorded revision, syntax-checked the helper, checked the Git archive layout and compared the six new full-output digests to main. The measured binaries were built by the named trial scripts. The clean-machine rebuild procedure has not itself been exercised end to end.

### Next experiments

I would split the JS reader change into its two individual tag checks, then measure both against the combined reader on more than one Node version. The computed fallback and the initial versus repeat gap are the main reasons. For Rust, a short scalar prefix could reduce the overhead of switching to vector classification on tiny names. The final session below tested the proposed whitespace change. For the default JS path, use the native writer timings to guide further work and profile the program getter separately before combining more changes. The dominant cost is still building the JS objects.

## Final checks on 14 December

The final run tested a Rust indentation change and two combinations. The first combines the Rust scanner with the JS reader for dotted expressions and call targets. The second combines that same JS reader with preallocated token arrays. Both combinations use existing release libraries paired with the JS files from their respective worktrees. I checked SHA-256 hashes and file differences before timing. No compiler flags, language settings, AST fields or diagnostics were disabled for these comparisons.

All measured runs are sequential. The published package and local builds use the original `experimentalRawTransfer` option for ordinary raw comparisons. The benchmark's original pass loop differs from the local copy only in the imported adapter. The only adapter change supplies the requested local package path. Every process consumes a full 8,662-file AST pass with 163,777 top-level statements, after 128 warm-up calls. Fresh processes measure the parse loop, excluding process startup and file reads. Token experiments use `rawTransfer: true` with `experimentalTokens: true` and a separate release build with the tokens feature. They measure different work and must be compared within their group.

The headline measurements and new comparisons can be independently checked from extracted traces with `python3 verify-final.py --final --confirm`. The script checks chronological per-file completion times, failure counts, statement counts and launch order for the new fresh trials. It computes the historical figures directly from the original data as well. See [recalculated timings](evidence/verified-timings.md).

### Skip runs of indentation with eight-byte comparisons

`perf/indentation-words` (`1528392e`) is independent against upstream main. On the first line break, the lexer takes complete eight-byte chunks from the remaining source, reads each as a little-endian integer and XORs it with eight spaces. A zero result skips the chunk. Otherwise the trailing zero count divided by eight locates the first differing byte. The existing scanner handles the rest, including tabs, more line breaks, Unicode whitespace and EOF. Every advance crosses proven ASCII spaces. The code makes no unaligned pointer loads and never inspects an incomplete chunk as a word.

The physical text contains 2,450,833 line breaks, all LF. Of these, 2,058,826 precede at least one space and 790,549 precede eight or more (32.3%). This count includes lines inside strings and comments. `bench/final-corpus.mjs` also resolved the difference between Rust and JS counts. The four extra JS statements are four `use strict` directives stored separately in the Rust AST.

| First comparison vs main | Main median, ms | Trial median, ms | Paired reduction | Wins |
| --- | ---: | ---: | ---: | ---: |
| Pure Rust | 478.13 | 485.16 | 1.85% | 18/32 |
| Native raw thread CPU | 637.15 | 598.41 | 4.42% | 20/32 |
| Native raw elapsed | 633.49 | 599.37 | 2.09% | 22/32 |
| Fresh raw | 1,871.55 | 1,782.34 | 7.13% | 16/20 |

The pure Rust trial ran two ABBA and two BAAB blocks, four measured passes after one warmup per launch. The slowdown between medians and small paired improvement point in different directions. The native binding runs used 16 measured passes in each order, reversing every 64 files. Fresh pairs used ten rounds per starting order. Their middle half ranged from 1.32% to 13.41% faster, with a worst pair 41.91% slower.

| 1,024 statements per native call | Main median, µs | Trial median, µs | Paired reduction | Wins |
| --- | ---: | ---: | ---: | ---: |
| LF, zero spaces | 33.28 | 34.67 | −5.76% | 10/32 |
| LF, two spaces | 32.44 | 32.11 | −0.82% | 14/32 |
| LF, eight spaces | 40.09 | 38.14 | 3.87% | 20/32 |
| LF, 32 spaces | 63.37 | 56.95 | 8.41% | 28/32 |
| LF, 64 spaces | 85.56 | 67.33 | 19.37% | 31/32 |
| CRLF, 64 spaces | 80.36 | 81.17 | −1.14% | 15/32 |
| LF, mixed zero to twelve spaces | 36.26 | 36.11 | 2.30% | 17/32 |

On CRLF the first byte after CR is still LF, so the new initial space check cannot skip the following run. In unindented files it adds work. The strongest result is specific to deeply indented LF input.

Both raw and default digests matched across the corpus plus 80 probes. Another 8,910 comparisons checked EOF, blank lines, indentation boundaries, tabs, irregular spaces, comments, invalid syntax and Unicode with sync and sampled async calls. Each focused launch checked an additional 56 cases. Reproduce from main using `experiments/indentwords-prototype.patch` in the `indentwords` worktree, `bash indent-trial.sh`, `bash parser-validation.sh indentwords indentwords` and `bash release-smoke.sh indentwords indentwords`. The summaries are in `evidence/indentwords-{focus,stats,edges}.log`.

Formatting and all-target, all-feature Clippy passed. Unfiltered Rust checks passed 128 unit and 15 other tests, with 14 ignored. The parser conformance summary matched the earlier identifier-scanner run, with 47,666 positive and 4,669 negative Test262 passes and the same existing Babel and TypeScript misses. No tracked snapshots changed.

### Ordinary raw transfer, five builds

This comparison ran 20 fresh processes for each version. I rotated the five builds by one position every two rounds, reversed every other round and completed two full cycles. That puts each build in each launch position four times. Main is the control for the percentage columns. The npm result is shown against main to keep the denominator consistent.

| Version | Median, ms | Paired reduction vs main | Middle half | Wins |
| --- | ---: | ---: | ---: | ---: |
| Upstream main | 2,524.95 | — | — | — |
| Indentation scanner | 2,532.33 | 5.42% | −13.80% to 11.83% | 11/20 |
| Scanner + member reader | 2,552.25 | 5.76% | −13.79% to 12.96% | 11/20 |
| Member reader | 2,575.06 | −4.99% | −14.39% to 8.97% | 8/20 |
| npm 0.162.0 | 4,264.18 | −71.48% | −80.29% to −57.20% | 0/20 |

In this later window, main took 40.79% less time than npm between medians (20/20 wins). The earlier gap was 40.45%. These are observations for this particular npm package and local toolchain. I cannot separate upstream code changes from the published binary's build settings. Neither difference is credited to these patches.

For indentation, the median change in total time over adjacent forward and reverse rounds was 1.58% faster (6/10 blocks). For the combined scanner and JS reader, compare against both separate components. It was 0.44% faster than the JS reader by paired median (10/20 wins) and 2.52% faster than the scanner alone (11/20 wins). The per-round and two-round comparisons appear in `evidence/finalstandard-matrix.json`. Each two-round result sums the time in two adjacent opposite-order passes before calculating the percentage change. These groups reuse the same observations.

The combined reader and lexer won 11/20 rounds over main but only four of ten two-round blocks, where its median total was 0.28% slower. I did not promote this combination to another series. To reproduce, apply `experiments/indentwords-prototype.patch` to `ee8d46c5` in the `memberindent` worktree. Use `bash memberindent-check.sh` and `bash final-comparison.sh standard` with the standalone builds present.

**Main had the lowest median in the final ordinary raw comparison.** The scanner won 16/20 initially and 11/20 on repeat. Pooled over 40 pairs the median fell 2,222.78 → 2,085.37 ms (6.30% paired reduction, 27 wins). The apparent 5.42% paired improvement on repeat coexists with a slightly higher overall median because one statistic compares matched rounds and the other compares the two distributions. Grouping adjacent forward and reverse rounds reduced the estimate to 1.58%, with 6/10 wins. The strongest support is for deeply indented LF files. The member reader's initial fresh win also weakened on repeat. I would test both on the intended workload before adoption.

### Raw tokens with and without the member reader

I paired two JS readers with and without the token array patch, for four variants. The native library was identical in all four, with the allocator and token features enabled. In each experiment all four versions occupied each launch position twice over eight rounds. The second experiment reversed the initial order.

**Read the token count.** Each pass checks 15,285,009 tokens without iterating through the array after parsing.

| Version | Median, ms | Paired reduction vs main | Middle half | Wins |
| --- | ---: | ---: | ---: | ---: |
| Array + member reader | 2,797.96 | 14.37% | 8.47% to 21.57% | 7/8 |
| Token array | 2,991.72 | 11.27% | 3.83% to 16.98% | 6/8 |
| Main with tokens | 3,139.60 | — | — | — |
| Member reader | 3,228.04 | 6.51% | 1.68% to 11.45% | 6/8 |

Adding preallocation to the member reader was 11.11% faster (6/8 wins). Adding the member reader to preallocation was 7.72% faster (5/8 wins).

**Read every token.** After each parse, sum offsets and lengths of token type and value. Every pass produced the same checksum of 2,075,848,451,804.

| Version | Median, ms | Paired reduction vs main | Middle half | Wins |
| --- | ---: | ---: | ---: | ---: |
| Member reader | 2,980.60 | 5.25% | −8.26% to 10.58% | 5/8 |
| Main with tokens | 3,015.11 | — | — | — |
| Token array | 3,029.92 | 0.98% | −13.93% to 9.30% | 4/8 |
| Array + member reader | 3,135.72 | −0.36% | −12.80% to 5.57% | 4/8 |

Adding preallocation to the member reader was 3.11% slower (1/8 wins). Adding the member reader to preallocation was 2.40% faster (5/8 wins).

`perf/raw-tokens-members` (`3bc9cdcc`) adds the preallocation change from `6e62916c` to the member reader at `ee8d46c5`. Its mail series includes both commits. It was retained for its token-count result. The ordinary benchmark leaves token collection disabled.

A separate eight-pair repeat against token-enabled main took 3,436.83 → 2,989.29 ms for the combined reader. The paired median was 9.92% faster (5/8 wins). Across both token-count trials the medians were 3,250.47 → 2,903.74 ms. The combined reader was **12.53% faster by paired median** (12/16 wins). The middle half of paired changes ran from 1.76% to 20.55%. When traversing every token it was 0.36% slower (4/8 wins). Both tests pay for creating the array. Only the latter also reads every element after parsing.

For a fresh run, use `bash final-comparison.sh prepare`, then the `count` and `walk` modes and `bash final-confirm.sh`. The confirmation reverses the first head-to-head launch order and alternates each round. The four-way run uses different processes from the confirmation. The token reader is opt-in. Earlier array-only estimates are also recalculated with the additional four-way measurements in the timing audit.

### Correctness, patch selection and reproducibility

All three new release variants passed 320 parser API checks apiece. The scanner-plus-reader combination matched the full raw digest, the 8,910 whitespace comparisons, 224 dispatch cases and 160 identifier cases. For the combined token reader I compared JS ASTs, module records, comments, diagnostics and all 15,285,009 token records across the corpus with upstream. All matched. The extra 192 comparisons exercise both AST modes, ranges, parents, recovery, regexes, escaped names and sync and async calls. These checks cover Linux x86-64 on the versions recorded in the protocol. They cannot guarantee behavior on every platform or on untested inputs.

The [branch index](evidence/branch-index.md) gives commit order and direct links for all retained branches. Every archived mail patch reconstructs the Git tree of its named tip from `f6bebcc9`. The original keyword and SIMD identifier experiments added unit tests in the lexer, while the repo asks for conformance testing there. I preserved the original commits and provided four alternative review diffs that omit just the new test modules, including the two keyword-based combinations. `review-parser.py` verifies each alternative against its original tree in a temporary index. The production code is identical. Use either a full mail series or its review diff, never both.

The evidence archive includes scripts, validation logs, full per-file traces and rejected prototypes. See [the replay guide](REPLAY.md) for a clean build and [the recalculation](evidence/verified-timings.md) for the underlying comparisons. The clean-machine procedure was checked in parts. It was not exercised end to end in a second environment.


The token-enabled coverage run passed 239,753 tests over six files. I edited the outer shell driver during the run, and it reported a trailing syntax error after the test command had written its passing summary. The driver now passes `bash -n`. I reran the token comparison and digest checks successfully with the corrected driver. I did not rerun the entire Vitest suite after fixing the driver. This did not change the code under test. See `evidence/tokenmembers-test.log` for the Vitest output and `evidence/final-driver.log` for the driver check.

### Further work

1. Split the object and callee shortcuts into independent reader trials. Repeat the current public-option comparison on more than one Node version and include computed-property-heavy code.
2. Test a short input guard for LF indentation and handle CRLF as a pair before the word scan. Profile minified files with no indentation as a regression control.
3. Compare token array allocation on applications that traverse and retain their tokens. The allocation, count and traversal measurements answer different questions.
4. For the default binding, profile the JS getter, object creation and garbage collection separately. Any change to string ownership should also pass the outstanding-request and errors-only memory checks.
