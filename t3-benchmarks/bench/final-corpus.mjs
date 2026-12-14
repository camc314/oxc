// Untimed checks for the final release candidates. Run from the benchmark checkout.
import assert from 'node:assert/strict';
import {readFileSync} from 'node:fs';
import {loadFile} from './bench/corpus.mjs';
const paths=JSON.parse(readFileSync('results/files.json'));
assert.equal(paths.length,8662);
assert.deepEqual(readFileSync('../paths','utf8').trimEnd().split('\n'),paths);
const text = f=>readFileSync('bench/'+f+'.mjs','utf8');
assert.equal(text('pass').replace('./parsers.mjs','./local-parsers.mjs'),text('local-pass'));
assert.equal(text('parsers').replace("import('oxc-parser')","import(process.env.OXC ?? 'oxc-parser')"),text('local-parsers'));
const variants=await Promise.all(['head','indentwords'].map(v=>import('../builds/'+v+'/src-js/index.js')));
let statements=0,directives=0,lines=0,lf=0,spaces=0,words=0;
const lengths=new Map();
for(const path of paths){
 const {text,lang,sourceType}=loadFile(path);
 const opts={lang,sourceType,rawTransfer:true};
 const [a,b]=variants.map(p=>p.parseSync(path,text,opts));
 assert.equal(a.errors.length+b.errors.length,0);
 assert.equal(a.program.body.length,b.program.body.length);
 const ds=a.program.body.filter(e=>typeof e.directive==='string');
 if(ds.length){
  assert.deepStrictEqual(ds,b.program.body.filter(e=>typeof e.directive==='string'));
  console.log(path,ds.map(e=>e.directive));
 }
 statements+=a.program.body.length;
 directives+=ds.length;
 // Physical lines, including comments and strings, not a count of lexer calls.
 for(const m of text.matchAll(/(\r\n?|\n)( *)/g)){
  lines++;
  if(m[1]!=='\n')continue;
  lf++;
  const n=m[2].length;
  if(n>0)spaces++;
  if(n>=8)words++;
  lengths.set(n,(lengths.get(n)??0)+1);
 }
}
console.log({files:paths.length,statements,directives,bodyOnly:statements-directives,lines,lf,spaces,words});
console.log('LF followed by spaces, length/count',JSON.stringify([...lengths].sort(([a],[b])=>a-b)));
assert.equal(statements,163777);
assert.equal(statements-directives,163773);
