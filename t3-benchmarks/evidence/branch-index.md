# Oxc patch series

Apply any one row to `f6bebcc93578755daa0e9701e19090cefb0fd284` with `git am < patches/NAME.patch`. The bundle also requires this base. Each row includes all prerequisites, listed in application order.

| Branch and patch | Commits from main | Changes in order |
| --- | --- | --- |
| [`perf/keyword-edges`](../patches/keyword-edges.patch) | `71c87188` | hash keyword edges before checking the middle |
| [`perf/utf16-chunks`](../patches/utf16-chunks.patch) | `6dec2dd1` | scan UTF-8 offsets in safe 64-byte chunks |
| [`perf/refresh-buffer-timer`](../patches/refresh-buffer-timer.patch) | `54f4a485` | refresh the raw buffer cache timer on synchronous reuse |
| [`perf/direct-buffer-write`](../patches/direct-buffer-write.patch) | `738674d9` | write UTF-8 directly into the cached raw transfer buffer |
| [`perf/combined`](../patches/combined.patch) | `71c87188` → `654041d1` → `c3739b92` | hash keyword edges before checking the middle → refresh the raw buffer cache timer on synchronous reuse → write UTF-8 directly into the cached raw transfer buffer |
| [`perf/group-imports`](../patches/group-imports.patch) | `6b8c1f6a` | group import specifiers once for both transfer paths |
| [`perf/index-import-bindings`](../patches/index-import-bindings.patch) | `713af8c3` | index import names when resolving large export lists |
| [`perf/compact-json-spans`](../patches/compact-json-spans.patch) | `5c8a13e1` | write compact span fields with one reservation |
| [`perf/raw-export-groups`](../patches/raw-export-groups.patch) | `531a6d83` | reuse and group local export entries in raw transfer |
| [`perf/typed-json-objects`](../patches/typed-json-objects.patch) | `3fe02c76` | write the compact object prefix and type in one operation |
| [`perf/small-radix-bigint`](../patches/small-radix-bigint.patch) | `de8ca96b` | convert short nondecimal BigInt literals with u128 |
| [`perf/shared-deserializers`](../patches/shared-deserializers.patch) | `c616660c` | share identical raw identifier deserializers |
| [`perf/compact-json-stack`](../patches/compact-json-stack.patch) | `5c8a13e1` → `5f5f3442` | write compact span fields with one reservation → coalesce object prefixes on the compact span branch |
| [`perf/raw-token-array`](../patches/raw-token-array.patch) | `6e62916c` | allocate the raw token array at its final length |
| [`perf/napi-export-runs`](../patches/napi-export-runs.patch) | `dc514699` | collect ordered N-API exports by statement |
| [`perf/bulk-quoted-text`](../patches/bulk-quoted-text.patch) | `ea6dad99` | switch to bulk search in long quoted literals |
| [`perf/raw-ascii-prefix`](../patches/raw-ascii-prefix.patch) | `aece77ac` | skip four ASCII bytes per raw prefix check |
| [`perf/json-export-stack`](../patches/json-export-stack.patch) | `5c8a13e1` → `5f5f3442` → `8c477a37` | write compact span fields with one reservation → coalesce object prefixes on the compact span branch → combine ordered exports with compact JSON serialization |
| [`perf/simd-strings`](../patches/simd-strings.patch) | `c780bc48` | use the comment chunk matchers to scan quoted strings |
| [`perf/compact-identifiers`](../patches/compact-identifiers.patch) | `89513f06` | coalesce the fields of compact identifier leaves |
| [`perf/external-json`](../patches/external-json.patch) | `98d98008` | transfer ASCII JSON via N-API 10 (reject for peak RSS) |
| [`perf/async-raw-queue`](../patches/async-raw-queue.patch) | `ff35a629` | drain asynchronous raw requests in FIFO batches |
| [`perf/simd-identifier-scan`](../patches/simd-identifier-scan.patch) | `eaf52757` | scan long ASCII identifier tails with SSE2 |
| [`perf/identifier-json-stack`](../patches/identifier-json-stack.patch) | `5c8a13e1` → `5f5f3442` → `a8e5970d` | write compact span fields with one reservation → coalesce object prefixes on the compact span branch → specialize compact identifier leaves on the JSON stack |
| [`perf/napi-utf16-bound`](../patches/napi-utf16-bound.patch) | `85a067e0` | bound the source allocation from the UTF-16 length |
| [`perf/raw-member-dispatch`](../patches/raw-member-dispatch.patch) | `ee8d46c5` | specialize raw member objects and call targets |
| [`perf/indentation-words`](../patches/indentation-words.patch) | `1528392e` | skip indentation with word comparisons after a line break |
| [`perf/raw-tokens-members`](../patches/raw-tokens-members.patch) | `ee8d46c5` → `3bc9cdcc` | specialize raw member objects and call targets → preallocate raw tokens alongside member dispatch |
| [`perf/raw-reader-stack`](../patches/raw-reader-stack.patch) | `71c87188` → `654041d1` → `c3739b92` → `a1aadc4f` | hash keyword edges before checking the middle → refresh the raw buffer cache timer on synchronous reuse → write UTF-8 directly into the cached raw transfer buffer → share identifier readers on the combined raw branch |

## Review copies without added lexer tests

The original series retain the experiment commits. The four alternative diffs below include all production changes from main and omit only a new test module to follow Oxc’s parser conformance guidance. Apply one with `git apply review/NAME.diff` on the same upstream commit. The verification log is [here](review-parser.log).

- [combined](../review/combined.diff)
- [keyword-edges](../review/keyword-edges.diff)
- [raw-reader-stack](../review/raw-reader-stack.diff)
- [simd-identifier-scan](../review/simd-identifier-scan.diff)
