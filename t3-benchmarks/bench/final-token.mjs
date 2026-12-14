import assert from 'node:assert/strict';
import {readFileSync} from 'node:fs';
import {createHash} from 'node:crypto';
import {loadFile} from './bench/corpus.mjs';
const [a,b]=await Promise.all(process.argv.slice(2).map(name=>import('../builds/'+name+'/src-js/index.js')));
let files=0,tokens=0,checks=0;
const hash=createHash('sha256');
const flags={rawTransfer:true,experimentalTokens:true};
for(const path of JSON.parse(readFileSync('results/files.json'))){
 const {text,lang,sourceType}=loadFile(path),opts={...flags,lang,sourceType};
 const ref=a.parseSync(path,text,opts);
 const actual=b.parseSync(path,text,opts);
 assert.equal(ref.errors.length+actual.errors.length,0);
 for(const k of ['program','comments','module','errors'])assert.deepStrictEqual(ref[k],actual[k],path);
 const serialized=JSON.stringify(ref.tokens);
 assert.ok(serialized===JSON.stringify(actual.tokens),path);
 hash.update(serialized);
 tokens+=ref.tokens.length;
 files++;
}
assert.ok(tokens>1000000);
for(const astType of ['js','ts']) for(const range of [false,true]) for(const experimentalParent of [true,false]){
 for(const text of [
  '', '/*only comment*/', '#!/usr/bin/env node\n42;',
  'const a = ;', 'const π=0x123n; let x=/a[\\/]b/giu; /*🦀*/',
  'class A { #\\u0078 = 1; x(){return this.#x;} }', 'let \\u0061 = 0;',
  'let x = `Hi ${foo()}!`;', 'const el = <C x="🎱">π</C>;', 'const x: A<B<C>> = a as any;',
  'function f(){return ["a",...Array(4)]}', 'const r = /[x/]/;'
 ]){
  const opts={...flags,astType,range,experimentalParent};
  const ref=a.parseSync('x.tsx',text,opts);
  for(const result of [b.parseSync('x.tsx',text,opts), await b.parse('x.tsx',text,opts)]){
    assert.deepStrictEqual(result,ref);
    checks++;
  }
 }
}
console.log(JSON.stringify({files,tokens,checks,sha256:hash.digest('hex')}));
