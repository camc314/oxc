import assert from 'node:assert/strict';
import { readFileSync, writeFileSync } from 'node:fs';
import { stripVTControlCharacters } from 'node:util';
import { loadFile } from './corpus.mjs';
import { loadParser } from './current-parsers.mjs';

const [name, output] = process.argv.slice(2);
const parse = await loadParser(name);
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
writeFileSync(output, JSON.stringify({ name, totalMs: elapsedMs.at(-1), elapsedMs, failures, statements }));
