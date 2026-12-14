import assert from 'node:assert/strict';
import { readFileSync, writeFileSync } from 'node:fs';
import { stripVTControlCharacters } from 'node:util';
import { loadFile } from './corpus.mjs';
const {parseSync}=await import(process.env.OXC);

const [name, output] = process.argv.slice(2);
let tokens=0,checksum=0;
function parse({path,text,lang,sourceType}){
 const r=parseSync(path,text,{lang,sourceType,rawTransfer:true,experimentalTokens:true});
 if(r.errors.length)throw new SyntaxError(r.errors[0].message);
 const list=r.tokens;
 tokens+=list.length;
 for(let i=0;i<list.length;i++){
   const t=list[i];
   checksum+=t.start+t.end+t.type.length+t.value.length;
 }
 return r.program;
}
const paths = JSON.parse(readFileSync('results/files.json', 'utf8'));
const files = paths.map(loadFile);

function consume(file) {
  const program = parse(file);
  assert.ok(Array.isArray(program.body), 'Expected a JS AST with a body array');
  return program.body.length;
}
assert.equal(consume({ path: 'test.tsx', lang: 'tsx', sourceType: 'module', text: 'const el: JSX.Element = <div/>;' }), 1);
assert.throws(() => consume({ path: 'invalid.js', lang: 'js', sourceType: 'module', text: 'const =' }));

// Warm on an evenly spaced sample of the same files in each fresh process.
for (let i = 0; i < 128; i++) {
  try { consume(files[Math.floor(i * files.length / 128)]); } catch { /* recorded in the measured pass */ }
}
global.gc();
tokens=0;checksum=0;
const failures = [];
const elapsedMs = new Array(files.length);
let statements = 0;
const start = performance.now();
for (const [index, file] of files.entries()) {
  try {
    statements += consume(file);
  } catch (error) {
    failures.push({ index, path: file.path, message: stripVTControlCharacters(String(error.message ?? error)).slice(0, 1600) });
  }
  elapsedMs[index] = performance.now() - start;
}
assert.equal(tokens,+process.env.EXPECTED_TOKENS);
writeFileSync(output, JSON.stringify({ name,tokens,checksum, totalMs: elapsedMs.at(-1), elapsedMs, failures, statements }));
