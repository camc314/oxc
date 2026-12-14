# Oxc parser performance on T3 Code

**The biggest ordinary raw gain was already on upstream main.** In the final comparison, npm took 4.264 s and main took 2.525 s per corpus pass, a 40.79% lower median. Main won all 20 pairs against npm and had the lowest overall median among the five builds. None of my changes established a reliable end-to-end win for ordinary fresh JS parsing.

For consumers of raw tokens, the [combined reader](patches/raw-tokens-members.patch) was 12.53% faster by paired median over 16 token-count pairs (12 wins). With a full token walk it was 0.36% slower (4/8 wins). For native JSON consumers, the [guarded writer](patches/identifier-json-stack.patch) reduced the isolated compact median by 33.83% and won 12/12. Fresh default JS split 4/8 after deserialization. I would evaluate those changes separately on the intended workload.

## What changed since npm?

In the first interleaved comparison, raw parsing took **2.791 s on npm and 1.662 s on upstream main**. That 40.5% reduction predates these changes. Default parsing took 11.272 s and 11.439 s respectively. Both builds reported version 0.162.0. The raw comparison used eight rounds and the default comparison five. The [full report](RESULTS.md) also includes the original multi-parser benchmark and later repeats.

## Final raw comparison

Twenty fresh processes per build, with launch position balanced across all five builds. Times are milliseconds for all 8,662 files. Positive percentages mean faster than upstream main. The middle half is the interquartile range of the paired changes.

| Version | Median, ms | Paired reduction vs main | Middle half | Wins |
| --- | ---: | ---: | ---: | ---: |
| Upstream main | 2,524.95 | — | — | — |
| Indentation scanner | 2,532.33 | 5.42% | −13.80% to 11.83% | 11/20 |
| Scanner + member reader | 2,552.25 | 5.76% | −13.79% to 12.96% | 11/20 |
| Member reader | 2,575.06 | −4.99% | −14.39% to 8.97% | 8/20 |
| npm 0.162.0 | 4,264.18 | −71.48% | −80.29% to −57.20% | 0/20 |

**Main had the lowest median in the final ordinary raw comparison.** The [indentation scanner](patches/indentation-words.patch) won 16/20 initially and 11/20 on repeat, for a pooled 6.30% paired reduction over 40 comparisons. The apparent 5.42% paired improvement on repeat coexists with a slightly higher overall median because one statistic compares matched rounds and the other compares the two distributions. Grouping adjacent forward and reverse rounds reduced the estimate to 1.58%, with 6/10 wins. The strongest support is for deeply indented LF files. The member reader's initial fresh win also weakened on repeat. I would test both on the intended workload before adoption.

## Earlier trials by stage

Times are milliseconds per complete pass of 8,662 files unless the row describes a different workload. Each row has its own control. Before and after are medians. Paired reduction is the median of the percentage reductions calculated within rounds. A win means the candidate took less time. These percentages cannot be added.

| Workload | Before | After | Paired reduction | Wins | Candidate |
| --- | ---: | ---: | ---: | ---: | --- |
| Fresh raw with tokens | 2,371.59 | 2,216.54 | 5.20% | 14/16 | [Token array](patches/raw-token-array.patch) |
| Raw JS decode CPU | 746.64 | 709.24 | 3.87% | 22/32 | [Member reader](patches/raw-member-dispatch.patch) |
| Warm raw end to end | 1,496.42 | 1,452.31 | 1.62% | 21/32 | Member reader |
| Fresh raw, original benchmark flag | 1,942.80 | 1,881.70 | 7.22% | 17/24 | Member reader |
| Fresh raw, current flag | 2,180.20 | 2,200.05 | −1.10% | 8/16 | Member reader |
| Compact JSON from parsed trees | 1,276.58 | 844.75 | 32.75% | 12/12 | [Guarded JSON stack](patches/identifier-json-stack.patch) |
| Ranged JSON from parsed trees, vs stack parent | 1,207.87 | 918.68 | 21.82% | 11/12 | Guarded JSON stack |
| Native default before getters | 2,016.71 | 1,797.16 | 9.64% | 10/12 | Guarded JSON stack |
| Fresh default JS | 14,598.42 | 13,850.74 | 1.42% | 4/8 | Guarded JSON stack |
| 32,768 tiny asynchronous raw parses queued together | 1,586.68 | 684.54 | 51.12% | 15/16 | [Async queue](patches/async-raw-queue.patch) |

- **Tokens** benefit from allocating the result array once. This requires opt-in raw tokens. A separate trial walking every token won only 3/8 pairs.
- **Member reads** skip a large expression switch for two common shapes. The initial improvement weakened on repeat. The flag trials ran at different times and cannot isolate an effect of flag spelling.
- **JSON** benefits from combining common writes and reusing range digits. The parent was already competitive on compact output. Constructing JS objects still dominates the default path.
- **Async queues** benefit under a large backlog of tiny requests. This workload differs from the synchronous benchmark.

## Final token comparison

The same four builds ran eight rounds per workload. All returned 15,285,009 tokens per pass. The middle half and paired reduction columns use the corresponding token-enabled upstream build.

**Read the count**

| Version | Median, ms | Paired reduction vs main | Middle half | Wins |
| --- | ---: | ---: | ---: | ---: |
| Array + member reader | 2,797.96 | 14.37% | 8.47% to 21.57% | 7/8 |
| Token array | 2,991.72 | 11.27% | 3.83% to 16.98% | 6/8 |
| Main with tokens | 3,139.60 | — | — | — |
| Member reader | 3,228.04 | 6.51% | 1.68% to 11.45% | 6/8 |

**Traverse every token**

| Version | Median, ms | Paired reduction vs main | Middle half | Wins |
| --- | ---: | ---: | ---: | ---: |
| Member reader | 2,980.60 | 5.25% | −8.26% to 10.58% | 5/8 |
| Main with tokens | 3,015.11 | — | — | — |
| Token array | 3,029.92 | 0.98% | −13.93% to 9.30% | 4/8 |
| Array + member reader | 3,135.72 | −0.36% | −12.80% to 5.57% | 4/8 |

A separate eight-pair repeat against token-enabled main took 3,436.83 → 2,989.29 ms for the combined reader. The paired median was 9.92% faster (5/8 wins). Across both token-count trials the medians were 3,250.47 → 2,903.74 ms. The combined reader was **12.53% faster by paired median** (12/16 wins). The middle half of paired changes ran from 1.76% to 20.55%. When traversing every token it was 0.36% slower (4/8 wins). Both tests pay for creating the array. Only the latter also reads every element after parsing.

## What I would leave out

The SSE2 identifier scanner cut the median for 256-byte names by 30%, but mixed names slowed by 10.5%. The N-API buffer experiment doubled queued RSS growth at the 64 KiB threshold and lost five of six fresh pairs. External JSON strings increased errors-only peak memory by 74%. Combining Rust keyword classification with the JS reader also failed to improve fresh performance reliably.

## Review and reproduce

Use the [branch index](evidence/branch-index.md) to select **one complete series** against upstream `f6bebcc93578755daa0e9701e19090cefb0fd284`. Every series includes its dependencies. The [replay instructions](REPLAY.md) require the full evidence ZIP. Node 24.22.3 and Rust 1.100.1 ran on Linux x86-64. Interleaving reduces host drift, but repeat variability and the number of candidates screened limit confidence in small effects.

The member reader and the combined token reader each passed 239,753 JS checks. The detailed log records an outer shell error after the latter suite completed and how it was checked. The lexer and serializer retained their respective conformance summaries, including existing failures. An upstream malformed JSX escape can still make the default JSON getter throw. Differential tests checked matching bytes and exception text. The [detailed log](RESULTS.md) distinguishes tested paths and limitations for each patch.

See [all recalculated timings](evidence/verified-timings.md) and the [final experiments](RESULTS.md#final-checks-on-14-december). The experiment branches are listed in the [fork index](README.md#branches).
