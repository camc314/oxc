import assert from 'node:assert/strict';
import {parseSync as before} from '../builds/head/src-js/index.js';
import {parseSync as after,parse as afterAsync} from '../builds/group-clean/src-js/index.js';
import {readFileSync} from 'node:fs';
import {loadFile} from './bench/corpus.mjs';
const paths=JSON.parse(readFileSync('results/files.json'));
let total=0,high=0,max=0,maxPath,entries=0,repeated=0,upper=0;
for(const p of paths){
 const {path,text,lang,sourceType}=loadFile(p);
 const {staticImports}=after(path,text,{lang,sourceType,rawTransfer:true}).module;
 const n=staticImports.length, m=staticImports.reduce((r,d)=>r+d.entries.length,0);
 total+=n;entries+=m;upper+=m*n;
 if(n>=128)high++;
 if(n>max){max=n;maxPath=path;}
 if(new Set(staticImports.map(d=>d.moduleRequest.value)).size<n)repeated++;
}
console.log({total,entries,upper,high,max,maxPath,repeated});
const templates=['import "a";','import "π";','import {} from "b";','import { A, B as C } from "a";','import D, * as E from "b";','export * from "a";','await x;','import type { Foo } from "π";','declare module "a" { import { Q } from "c"; }','if (1) { import { X } from "b"; }','import("d");','import source wasm from "wasm";','import x from "\\ud800";','/*🐍*/import {a as b} from "x";'];
let n=0;
for(const rawTransfer of [true,false])for(const sourceType of ['unambiguous','module','script'])for(const a of templates)for(const b of templates){
 const text=a+'\n'+b+'\nimport { x as last } from "a";';
 const opts={rawTransfer,sourceType,range:true};
 const ref=before('x.ts',text,opts);
 assert.deepEqual(after('x.ts',text,opts).module,ref.module);
 assert.deepEqual((await afterAsync('x.ts',text,opts)).module,ref.module);
 n++;
}
console.log(n,'permutations, sync and async matched');
const source=Array.from({length:4096},(_,i)=>`import {x as a${i},y as b${i}} from "m${i%17}";`).join('\n');
const large=after('x.js',source,{rawTransfer:true});
assert.equal(large.errors.length,0);
assert.equal(large.program.body.length,4096);
assert.equal(large.module.staticImports.length,4096);
for(let i=0;i<4096;i++)assert.deepEqual(large.module.staticImports[i].entries.map(e=>e.localName.value),['a'+i,'b'+i]);
console.log('large raw group output verified');
