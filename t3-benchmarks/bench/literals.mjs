import assert from 'node:assert/strict';
import {readFileSync} from 'node:fs';
import {loadFile} from './bench/corpus.mjs';
const names=process.argv.slice(2);
const variants=await Promise.all(names.map(async name=>({
 native:(await import('../builds/'+name+'/src-js/bindings.js')).parseSync,
 api:await import('../builds/'+name+'/src-js/index.js')
})));
let cases=0;
for(const astType of ['js','ts'])for(const range of [true,false]){
 for(const showSemanticErrors of [true,false]){
  for(const text of [
   'const a = {hello:"π",r:/ab+/gi,b:1_234_567n};',
   'const r = /[\\/][\u2022]/g; const f = x => ({x,n:0xFFFFFFFFFFFFFFF1n});',
   'type N = 123n | -42n; type A<T extends 1n> = T;',
   'const str = `pre ${/a/u.test("a") ? 10n : 0n} end`;',
   'export default (a = (x=>1n))=>a(/x/);',
   'async function f(){ for await (const x of xs) yield 1n; }',
   'const tree = <C n={-123n}>{/abc/}</C>;',
   'let x = (1n,2n); const =;',
   'foo(/unclosed',
   'const str = "1n /a/g"; /* 1n */',
   'const a = 1 / 2; const b = 10;','const x = 0b11_11n;',
   'class A { x = /a/ms; static { this.y = 12n; } }',
   'const x = (() => { return /a/; })();',
   'if (a) /ab/.test(b);',''
  ]){
   const options={astType,range,showSemanticErrors,sourceType:'unambiguous'};
   const ref=variants[0].native('x.tsx',text,options).program;
   const r=variants[0].api.parseSync('x.tsx',text,options);
   for(const v of variants.slice(1)){
    assert.equal(v.native('x.tsx',text,options).program,ref);
    for(const alt of [v.api.parseSync('x.tsx',text,options),await v.api.parse('x.tsx',text,options)]){
     assert.deepEqual(alt.program,r.program);
     assert.deepEqual(alt.module,r.module);
     assert.deepEqual(alt.comments,r.comments);
     assert.deepEqual(alt.errors,r.errors);
     cases++;
    }
   }
  }
 }
}
console.log({cases});
