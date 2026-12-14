# Oxc parser experiments on T3 Code

[Summary](OVERVIEW.md) · [Detailed results](RESULTS.md) · [Verified timings](evidence/verified-timings.md) · [Reproduction guide](REPLAY.md) · [Patch dependencies](evidence/branch-index.md)

This branch holds the report, benchmark adapters and evidence for the December 2026 experiments. The parser changes live on the separate branches below. Each is based on [upstream Oxc at f6bebcc9](https://github.com/oxc-project/oxc/commit/f6bebcc93578755daa0e9701e19090cefb0fd284). Several branches are alternatives or contain earlier changes. Select one series at a time.

## Which tests used raw transfer?

| Path | What the results support |
| --- | --- |
| Ordinary synchronous raw transfer | Upstream main had the lowest median in the final five-way trial (2.525 s for 8,662 files vs 4.264 s for npm). The 40.79% gap predates these patches. |
| Raw transfer with experimental tokens | The [combined reader](https://github.com/camc314/oxc/tree/perf/raw-tokens-members) reduced paired time by 12.53% when reading the token count. Walking every token split 4/8 and was 0.36% slower by paired median. |
| Asynchronous raw transfer | The [queue change](https://github.com/camc314/oxc/tree/perf/async-raw-queue) helped a backlog of 32,768 tiny inputs. The effect was smaller on the T3 corpus. |
| Default JSON transfer | The [guarded writer](https://github.com/camc314/oxc/tree/perf/identifier-json-stack) reduced isolated serialization time by 33.83% between medians. Fresh JS totals split 4/8. |
| Rust parser only | The lexer experiments cover Rust parsing as well as separate native raw and full JS measurements. Short inputs and unindented text can regress. |

## Branches

The [full report](RESULTS.md) records negative results and test limitations. In particular, the external JSON and bounded input experiments have memory costs and are excluded from the recommended combinations. The [superseded imports commit](evidence/superseded-imports.patch) is included for audit only. Its tree matches the corrected branch, whose message uses the clean rebuild results.

| Branch | Tip | Changes from upstream |
| --- | --- | --- |
| [`perf/keyword-edges`](https://github.com/camc314/oxc/tree/perf/keyword-edges) | [`71c87188`](https://github.com/camc314/oxc/commit/71c87188789cb83918e5c2bd844fc199d32b5302) | hash keyword edges before checking the middle |
| [`perf/utf16-chunks`](https://github.com/camc314/oxc/tree/perf/utf16-chunks) | [`6dec2dd1`](https://github.com/camc314/oxc/commit/6dec2dd19b896d85f981aa691bb066033d67ca4a) | scan UTF-8 offsets in safe 64-byte chunks |
| [`perf/refresh-buffer-timer`](https://github.com/camc314/oxc/tree/perf/refresh-buffer-timer) | [`54f4a485`](https://github.com/camc314/oxc/commit/54f4a485ddb1a6cbcd655d390f142b17238a1cf1) | refresh the raw buffer cache timer on synchronous reuse |
| [`perf/direct-buffer-write`](https://github.com/camc314/oxc/tree/perf/direct-buffer-write) | [`738674d9`](https://github.com/camc314/oxc/commit/738674d9bccd89c8869b7c3b2ccf95ade371fd3a) | write UTF-8 directly into the cached raw transfer buffer |
| [`perf/combined`](https://github.com/camc314/oxc/tree/perf/combined) | [`c3739b92`](https://github.com/camc314/oxc/commit/c3739b92510395d376ca4995569e9fe52eacc41b) | hash keyword edges before checking the middle → refresh the raw buffer cache timer on synchronous reuse → write UTF-8 directly into the cached raw transfer buffer |
| [`perf/group-imports`](https://github.com/camc314/oxc/tree/perf/group-imports) | [`6b8c1f6a`](https://github.com/camc314/oxc/commit/6b8c1f6a52e96f3de30628e6591a22fad2e72b39) | group import specifiers once for both transfer paths |
| [`perf/index-import-bindings`](https://github.com/camc314/oxc/tree/perf/index-import-bindings) | [`713af8c3`](https://github.com/camc314/oxc/commit/713af8c32c2a305b94fe5f2b8872cf2d93940390) | index import names when resolving large export lists |
| [`perf/compact-json-spans`](https://github.com/camc314/oxc/tree/perf/compact-json-spans) | [`5c8a13e1`](https://github.com/camc314/oxc/commit/5c8a13e1e94672093e90e4ced66353828184c8d1) | write compact span fields with one reservation |
| [`perf/raw-export-groups`](https://github.com/camc314/oxc/tree/perf/raw-export-groups) | [`531a6d83`](https://github.com/camc314/oxc/commit/531a6d83abdde02cdb8864064421d8acf84f289d) | reuse and group local export entries in raw transfer |
| [`perf/typed-json-objects`](https://github.com/camc314/oxc/tree/perf/typed-json-objects) | [`3fe02c76`](https://github.com/camc314/oxc/commit/3fe02c762fdf4bca2aa69b35b27e8ba599d7b8df) | write the compact object prefix and type in one operation |
| [`perf/small-radix-bigint`](https://github.com/camc314/oxc/tree/perf/small-radix-bigint) | [`de8ca96b`](https://github.com/camc314/oxc/commit/de8ca96bd416965a5a979a3909b71db3345435f1) | convert short nondecimal BigInt literals with u128 |
| [`perf/shared-deserializers`](https://github.com/camc314/oxc/tree/perf/shared-deserializers) | [`c616660c`](https://github.com/camc314/oxc/commit/c616660cb464d1ec2376664388224cd6654129df) | share identical raw identifier deserializers |
| [`perf/compact-json-stack`](https://github.com/camc314/oxc/tree/perf/compact-json-stack) | [`5f5f3442`](https://github.com/camc314/oxc/commit/5f5f34426444b4a4fe286f74678d4cf47b60702d) | write compact span fields with one reservation → coalesce object prefixes on the compact span branch |
| [`perf/raw-token-array`](https://github.com/camc314/oxc/tree/perf/raw-token-array) | [`6e62916c`](https://github.com/camc314/oxc/commit/6e62916cb7a4bd013af0b4f5736d97539b2cf7bc) | allocate the raw token array at its final length |
| [`perf/napi-export-runs`](https://github.com/camc314/oxc/tree/perf/napi-export-runs) | [`dc514699`](https://github.com/camc314/oxc/commit/dc51469902a336266f968d91f7ee7f9fbb4d60d6) | collect ordered N-API exports by statement |
| [`perf/bulk-quoted-text`](https://github.com/camc314/oxc/tree/perf/bulk-quoted-text) | [`ea6dad99`](https://github.com/camc314/oxc/commit/ea6dad99054f5c6f478efbacdeaffd443afbddf5) | switch to bulk search in long quoted literals |
| [`perf/raw-ascii-prefix`](https://github.com/camc314/oxc/tree/perf/raw-ascii-prefix) | [`aece77ac`](https://github.com/camc314/oxc/commit/aece77ac870910fb7b89c39f363fd35e542e7e07) | skip four ASCII bytes per raw prefix check |
| [`perf/json-export-stack`](https://github.com/camc314/oxc/tree/perf/json-export-stack) | [`8c477a37`](https://github.com/camc314/oxc/commit/8c477a37a656ec7d927f1eabfae737a5a2ab7602) | write compact span fields with one reservation → coalesce object prefixes on the compact span branch → combine ordered exports with compact JSON serialization |
| [`perf/simd-strings`](https://github.com/camc314/oxc/tree/perf/simd-strings) | [`c780bc48`](https://github.com/camc314/oxc/commit/c780bc4823436ee2708e827ed7bcaa493cb33835) | use the comment chunk matchers to scan quoted strings |
| [`perf/compact-identifiers`](https://github.com/camc314/oxc/tree/perf/compact-identifiers) | [`89513f06`](https://github.com/camc314/oxc/commit/89513f06d5c03d7e64c2d8832e88a86bfef20501) | coalesce the fields of compact identifier leaves |
| [`perf/external-json`](https://github.com/camc314/oxc/tree/perf/external-json) | [`98d98008`](https://github.com/camc314/oxc/commit/98d980081dde048c99b4e5301dea9628b1239538) | transfer ASCII JSON via N-API 10 (reject for peak RSS) |
| [`perf/async-raw-queue`](https://github.com/camc314/oxc/tree/perf/async-raw-queue) | [`ff35a629`](https://github.com/camc314/oxc/commit/ff35a62932363a57f8d89d8d0b58dcd355d69cd0) | drain asynchronous raw requests in FIFO batches |
| [`perf/simd-identifier-scan`](https://github.com/camc314/oxc/tree/perf/simd-identifier-scan) | [`eaf52757`](https://github.com/camc314/oxc/commit/eaf527570838ff67301cc2d09b94f1b37e27984d) | scan long ASCII identifier tails with SSE2 |
| [`perf/identifier-json-stack`](https://github.com/camc314/oxc/tree/perf/identifier-json-stack) | [`a8e5970d`](https://github.com/camc314/oxc/commit/a8e5970d6b4aec796e43d05d51baa2dd6cd22ad5) | write compact span fields with one reservation → coalesce object prefixes on the compact span branch → specialize compact identifier leaves on the JSON stack |
| [`perf/napi-utf16-bound`](https://github.com/camc314/oxc/tree/perf/napi-utf16-bound) | [`85a067e0`](https://github.com/camc314/oxc/commit/85a067e0b61cb7a32624edd74eab65748659140c) | bound the source allocation from the UTF-16 length |
| [`perf/raw-member-dispatch`](https://github.com/camc314/oxc/tree/perf/raw-member-dispatch) | [`ee8d46c5`](https://github.com/camc314/oxc/commit/ee8d46c5e03be3a2046d906eb13784bd2a42dcc1) | specialize raw member objects and call targets |
| [`perf/indentation-words`](https://github.com/camc314/oxc/tree/perf/indentation-words) | [`1528392e`](https://github.com/camc314/oxc/commit/1528392e365387fa46058465206ad94843efc904) | skip indentation with word comparisons after a line break |
| [`perf/raw-tokens-members`](https://github.com/camc314/oxc/tree/perf/raw-tokens-members) | [`3bc9cdcc`](https://github.com/camc314/oxc/commit/3bc9cdccd89b6e96ae8c3c532db9fb3dc161fd7f) | specialize raw member objects and call targets → preallocate raw tokens alongside member dispatch |
| [`perf/raw-reader-stack`](https://github.com/camc314/oxc/tree/perf/raw-reader-stack) | [`a1aadc4f`](https://github.com/camc314/oxc/commit/a1aadc4f4c03b446f07c55f15379e21afdafa043) | hash keyword edges before checking the middle → refresh the raw buffer cache timer on synchronous reuse → write UTF-8 directly into the cached raw transfer buffer → share identifier readers on the combined raw branch |

## Check the data

Run these commands from this directory with Python 3.10 or newer. They use saved traces and do not rebuild the native modules.

```sh
python3 verify-final.py --final --confirm | diff -u evidence/verified-timings.md -
sha256sum -c SHA256SUMS
```

For a new benchmark, follow [REPLAY.md](REPLAY.md). Where it references the evidence ZIP, copy this directory's contents into the fresh workspace instead. Scripts referencing `/workspace` assume the original directory layout. Compiler outputs, dependency caches and the corpus checkout are excluded. The original [Git bundle](Oxc-branches.bundle) contains the 29 experiment heads and requires the upstream base.
