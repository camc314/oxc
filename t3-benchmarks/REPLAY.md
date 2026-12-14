# Reproduce a release comparison

Use the full evidence ZIP for the harness, logs and bundle. The smaller patch ZIP contains source changes and commit messages. All examples assume Linux x86-64 with glibc, Node 24.22.3, Rust 1.100.1, a working C/C++ toolchain, CMake, Python 3 and a writable `/workspace`. The first build needs access to the Cargo dependencies unless they are already cached.

## Set up once

Use a clean machine or an empty directory mounted at `/workspace`. Skip the setup in the original experiment workspace, where the repositories and dependencies already exist. Begin by cloning the repositories so that the ZIP can add its local harness files to the benchmark checkout.

```sh
cd /workspace
git clone https://github.com/chenjiahan/js-parser-benchmark-t3code.git bench
git -C bench checkout --detach 9490a6c637f07d6dc42362c275c503c3cd088e9a
git clone https://github.com/oxc-project/oxc.git oxc
git -C oxc checkout --detach f6bebcc93578755daa0e9701e19090cefb0fd284
(cd bench && npm ci)
unzip /path/to/Oxc-evidence.zip
git -C oxc bundle verify ../Oxc-branches.bundle
git -C oxc fetch ../Oxc-branches.bundle 'refs/heads/perf/*:refs/remotes/experiment/perf/*'
```

The next commands create the corpus in `bench/corpus` as in the benchmark README. Use the exact revision from this study. Verify the checkout and file list before timing.

```sh
git init bench/corpus
git -C bench/corpus remote add origin https://github.com/pingdotgg/t3code.git
git -C bench/corpus fetch --depth=1 origin 3e9ce2748b9bccd10cd839a2ccbf1d28728054cd
git -C bench/corpus checkout --detach FETCH_HEAD
(cd bench && node --input-type=module -e "import {listFiles} from './bench/corpus.mjs'; import {readFileSync} from 'node:fs'; import {deepStrictEqual} from 'node:assert'; deepStrictEqual(listFiles(), JSON.parse(readFileSync('results/files.json')))")
```

## Build and measure

This example compares the guarded JSON stack with upstream. Select another branch from `evidence/branch-index.md` to change candidates. Do not apply an independent patch on top of a stack that already includes it. On the original machine replace `refs/remotes/experiment/perf/...` with the local `perf/...` ref and use fresh directory names and build labels. Run `. ./env.sh` there to select the local toolchain. Always pin the upstream control by hash, since the primary checkout can be on an experiment branch.

```sh
cd /workspace
git -C oxc worktree add --detach ../control f6bebcc93578755daa0e9701e19090cefb0fd284
git -C oxc worktree add --detach ../candidate refs/remotes/experiment/perf/identifier-json-stack
bash replay-build.sh control newmain
bash replay-build.sh candidate newcandidate
(cd bench && node check.mjs newmain json > ../evidence/newmain-json.sha)
(cd bench && node check.mjs newcandidate json > ../evidence/newcandidate-json.sha)
diff evidence/{newmain,newcandidate}-json.sha
(cd bench && node json-check.mjs newmain newcandidate)
python3 compare.py retryA 8 json newmain newcandidate
python3 compare.py retryB 8 json newcandidate newmain
BASE=newmain python3 pool.py newcandidate retryA retryB
python3 paired-spread.py json newmain newcandidate retryA retryB
python3 file-latency.py json newmain newcandidate retryA retryB
```

The helper builds each release with a separate target directory. Each build label must be new. The comparison harness reuses recorded passes if the run directory already exists, so choose new run tags as well. Finish all builds before measuring. The default Node comparison reads the AST in a fresh process per pass and times the complete parse loop after 128 warmup calls. The harness checks for 8,662 files, no failures and 163,777 top-level statements.

For a raw-transfer comparison, use `raw` in place of `json` for the digest and timing commands. Omit `json-check.mjs` for raw-only changes. The original benchmark passes `experimentalRawTransfer`. To check the newer option instead, prefix each raw timing command with `OXC_PASS=bench/current-pass.mjs` and use new run tags. The token array comparison needs `allocator,tokens` as the third build argument on both sides and `OXC_PASS=bench/token-pass.mjs EXPECTED_TOKENS=15285009` for each comparison command. The asynchronous queue has a separate workload in `bench/async-fifo.mjs`. The memory-heavy external-string experiment requires `allocator,external-json` on the candidate and is unsuitable for general deployment.

The pool output gives the sample count, baseline and candidate medians in milliseconds, percentage reduction between medians, median paired percentage reduction and count of faster candidate runs. Positive reductions mean faster. The file-latency output uses the differences between consecutive completion timestamps, so individual intervals include GC and other process interruptions. It reports the median of each per-pass quantile, followed by paired change and wins.

The older named trial scripts are records of how to reproduce particular experiments in their original worktree layout. They expect the named controls and Rust harness binaries to have been built already. Source trees, corpus data, Node dependencies, executable harnesses and native libraries are not shipped in the ZIP.

## Isolate Rust parsing and serialization

The archive includes the two small Rust drivers, their manifests and lockfiles. With clean `control` and `candidate` Git worktrees from the steps above, run one comparison at a time. For the pure parser example, select the indentation branch or a different lexer experiment. For the serializer example, select the guarded JSON stack. Use unused output labels.

```sh
cd /workspace
bash replay-stage.sh rust control candidate parse-rerun
bash replay-stage.sh estree control candidate writer-rerun
```

Each command builds two isolated release binaries, then runs alternating ABBA and BAAB blocks. The helper uses eight processes per version. Rust parsing gets 32 measured passes per version. Serialization gets 24 measured passes per range setting, twice the sample count of the initial writer comparison. The Rust driver checks diagnostics and sums body entries. The serializer driver prepares the trees once per process, adjusts offsets and times serialization separately from JS. Look under `replay-stages/LABEL/` for revisions, logs and summaries. To validate manifest resolution without compiling, set `CHECK_ONLY=1` and choose another unused label. The two source drivers were used in the study. The new convenience wrapper was checked separately.

## Inspect a patch

```sh
git -C oxc worktree add --detach ../patch-review f6bebcc93578755daa0e9701e19090cefb0fd284
git -C patch-review am < patches/identifier-json-stack.patch
git -C patch-review log --oneline f6bebcc9..HEAD
```

A series contains all its prerequisites. For the four optional conformance-only review copies in `review/`, use `git -C patch-review apply ../review/keyword-edges.diff` on a fresh upstream worktree instead of importing the original mail series. See the branch index for the exact choices.

## Recalculate the final tables

From the extracted evidence directory run `python3 verify-final.py --final --confirm`. This reads saved results without rebuilding or retiming anything. It checks statements, file counts, timestamp order, token counts and checksums. Run `python3 final-tables.py finalstandard finalcount finalwalk` to recreate the per-control matrices and the three Markdown tables. These commands need Python 3.10 or newer.

The final rounds used the scripts below. The named scripts describe the original layout, which uses release snapshots under `builds/`. Choose unused run directories or use the generic commands above for new timings. Do not reuse old labels. The archived local scripts guard their measured outputs against accidental replacement.

| Stage | Script in the experiment workspace |
| --- | --- |
| Standalone lexer trial | `bash indent-trial.sh` |
| Validate JS plus lexer composition | `bash memberindent-check.sh` |
| Prepare the token-enabled snapshots and check output | `bash final-comparison.sh prepare` |
| Compare npm, main, whitespace, members and both | `bash final-comparison.sh standard` |
| Compare token-enabled builds | `bash final-comparison.sh count`, then `bash final-comparison.sh walk` |
| Repeat token and AST checks | `bash final-comparison.sh verify` |

The original worktree labels are `pristine` for upstream, `nofix` for the member reader, `indentwords` for the indentation scanner, `memberindent` for the combination with indentation and `tokenmembers` for the combination with token preallocation. To reconstruct a combination from its components, use a clean member-reader checkout, then apply `experiments/indentwords-prototype.patch` or `experiments/tokenmembers-tested.patch` respectively. The main and member snapshots are called `head` and `member`. The token-enabled main and preallocation builds are `tokenmain` and `tokenarray`. They share an identical native module. A named snapshot is a directory containing the JS package and a native module. The ZIP provides checksums for the native modules, not the compiled modules themselves.

The separate two-way confirmation uses `bash final-confirm.sh` and the same token-count adapter. The audit command above includes it.
