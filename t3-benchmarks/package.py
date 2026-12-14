from pathlib import Path
import subprocess as sp,zipfile,hashlib
root=Path('/workspace')
patches=root/'patches'
patches.mkdir(exist_ok=True)
def git(*args):
 return sp.check_output(['git','-C','oxc',*args],text=True).strip()
base=git('rev-parse','main')
index=['# Oxc patch series','',f'Apply any one row to `{base}` with `git am < patches/NAME.patch`. The bundle also requires this base. Each row includes all prerequisites, listed in application order.','', '| Branch and patch | Commits from main | Changes in order |','| --- | --- | --- |']
for ref in ['keyword-edges','utf16-chunks','refresh-buffer-timer','direct-buffer-write','combined','group-imports','index-import-bindings','compact-json-spans','raw-export-groups','typed-json-objects','small-radix-bigint','shared-deserializers','compact-json-stack','raw-token-array','napi-export-runs','bulk-quoted-text','raw-ascii-prefix','json-export-stack','simd-strings','compact-identifiers','external-json','async-raw-queue','simd-identifier-scan','identifier-json-stack','napi-utf16-bound','raw-member-dispatch','indentation-words','raw-tokens-members','raw-reader-stack']:
 b=sp.check_output(['git','-C','oxc','format-patch','--stdout','main..perf/'+ref])
 if b:(patches/(ref+'.patch')).write_bytes(b)
 commits=git('log','--reverse','--format=%H%x09%s','main..perf/'+ref).splitlines()
 changes=[line.split('\t',1) for line in commits]
 assert git('rev-parse',changes[0][0]+'^')==base
 ids=' → '.join('`'+h[:8]+'`' for h,_ in changes)
 titles=' → '.join(t.split(': ',1)[-1].replace('|','\\|') for _,t in changes)
 index.append(f'| [`perf/{ref}`](../patches/{ref}.patch) | {ids} | {titles} |')
index.extend(['','## Review copies without added lexer tests','','The original series retain the experiment commits. The four alternative diffs below include all production changes from main and omit only a new test module to follow Oxc’s parser conformance guidance. Apply one with `git apply review/NAME.diff` on the same upstream commit. The verification log is [here](review-parser.log).',''])
for f in sorted(Path('review').glob('*.diff')):
 index.append(f'- [{f.stem}](../{f})')
Path('evidence/branch-index.md').write_text('\n'.join(index)+'\n')
Path('evidence/patches-verified.log').write_bytes(sp.check_output(['python3','verify-patches.py']))
with zipfile.ZipFile('Oxc-evidence.zip','w',compression=zipfile.ZIP_DEFLATED) as z:
 for d in ['patches','runs','evidence','review']:
  for p in sorted(Path(d).rglob('*')):
   if p.is_file() and p.suffix!='.cpuprofile':z.write(p)
 for f in ['Oxc-branches.bundle','RESULTS.md','OVERVIEW.md','env.sh','snapshot.sh','js-snapshot.sh','compare.py','summarize.py','stats.py','keybench.py','keybench.sh','original.rs','keyword.rs','utf.rs','utf.sh','rustbench.sh','rustbench/src/main.rs','experiments/build-pgo.sh','experiments/inline.patch','experiments/singleton.patch','experiments/split.patch','timer-check.mjs','bench/bench/local-pass.mjs','bench/bench/local-parsers.mjs','variants/loop64.rs','variants/main.rs','hot.rs','group-stats.py','reexport-stats.py','est-stats.py','estbench.sh','estbench/src/main.rs','paired-results.py','force-rebuild.sh','audit.sh','audit-run.sh','focused-stats.py','binding-test.sh','exports-run.sh','exports-repeat.sh','make-archive.sh','package.py','generator-trial.sh','native-trial.sh','serializer-trial.sh','parser-validation.sh','typed-validation.sh','stack-trial.sh','js-confirm.sh','js-validate.sh','radix-final.sh','scalar-trial.sh','pool.py','js-tools-validate.sh','js-vitest.sh','validate-readers.py','verify-patches.py','paths','bench/results/files.json','bench/results/passes/5-1.json','bench/results/passes/6-1.json','estbench/Cargo.toml','estbench/Cargo.lock','rustbench/Cargo.toml','rustbench/Cargo.lock','bench/bench/token-pass.mjs','tokens-trial.sh','nativeexports-trial.sh','rust-trial.sh','rust-summary.py','nativeexports-confirm.sh','token-char.sh','paired-spread.py','bench/bench/token-walk.mjs','token-walk.sh','quoted-confirm.sh','prefix-prepare.sh','prefix-trial.sh','token-walk-decode.sh','prefix-subset.sh','four-stats.sh','jsonexports-test.sh','keyword-variants.sh','keyword-variants.py','keyword-stats.py','ident-json.sh','simdquotes-trial.sh','member-trial.sh','rawmix-trial.sh','external-trial.sh','ident-json-validation.sh','verify-binding-0630.sh','simd-extra.sh','identstack-trial.sh','async-fifo.sh','ident-guard.sh','external-stats.py','extjson-final.sh','release-smoke.sh','release-raw.sh','async-confirm.sh','identstack-validation.sh','file-latency.py','eststack-stats.py','idscan-mask.sh','idscan-trial.sh','indent-trial.sh','sourcebound-trial.sh','sourcebound-validation.sh','REPLAY.md','replay-build.sh','replay-stage.sh','member-focus.sh','member-confirm.sh','member-validate.sh','keymembers-trial.sh','sourcebound-memory.sh','ordered-blocks.py','verify-final.py','final-tables.py','review-parser.py','final-comparison.sh','memberindent-check.sh','final-confirm.sh','member-current.sh','member-warm.sh','bench/bench/current-pass.mjs','bench/bench/current-parsers.mjs']:
  if Path(f).exists(): z.write(f)
 for f in Path('experiments').glob('*.patch'):
  if str(f) not in z.namelist(): z.write(f)
 for f in Path('bench').glob('*.mjs'):z.write(f)
 z.writestr('build-checksums.txt',''.join(hashlib.sha256(p.read_bytes()).hexdigest()+'  '+str(p)+'\n' for p in sorted(Path('builds').glob('*/src-js/*.node')) if p.parent.parent.name!='split'))
with zipfile.ZipFile('Oxc-evidence.zip') as z:
 assert z.testzip() is None
 print(len(z.namelist()),Path('Oxc-evidence.zip').stat().st_size)
# Provide the series separately for reviewers who do not need the timing traces.
small=['RESULTS.md','OVERVIEW.md','REPLAY.md','evidence/branch-index.md','evidence/patches-verified.log']
small += ['evidence/review-parser.log','evidence/verified-timings.md']+[str(p) for p in sorted(Path('review').glob('*.diff'))]
small += ['patches/'+line.split()[0]+'.patch' for line in Path('evidence/patches-verified.log').read_text().splitlines()[1:]]
with zipfile.ZipFile('Oxc-patches.zip','w',compression=zipfile.ZIP_DEFLATED) as z:
 for f in small:z.write(f)
with zipfile.ZipFile('Oxc-patches.zip') as z:
 assert z.testzip() is None and z.namelist()==small
 for f in small: assert z.read(f)==Path(f).read_bytes()
artifacts=['RESULTS.md','OVERVIEW.md','Oxc-patches.zip','Oxc-evidence.zip','Oxc-branches.bundle']
Path('Oxc-SHA256SUMS.txt').write_text(''.join(hashlib.sha256(Path(f).read_bytes()).hexdigest()+'  '+f+'\n' for f in artifacts))
