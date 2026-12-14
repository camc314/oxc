import {readFileSync} from 'node:fs';
import {createHash} from 'node:crypto';
import {loadFile} from './bench/corpus.mjs';
const [version,mode]=process.argv.slice(2);
const {parseSync}=await import('../builds/'+version+'/src-js/index.js');
const hash=createHash('sha256');
function replace(key,v) {
  if(typeof v==='bigint') return ['bigint',v.toString()];
  if(v instanceof RegExp) return ['regex',v.source,v.flags];
  if(v===undefined) return ['undefined'];
  if(typeof v==='number' && (!Number.isFinite(v)||Object.is(v,-0))) return ['number',Object.is(v,-0)?'-0':String(v)];
  return v;
}
let count=0;
function check({path,text,lang,sourceType},options) {
 const {program,comments,module,errors}=parseSync(path,text,{lang,sourceType,rawTransfer:mode==='raw',...options});
 hash.update(JSON.stringify([program,comments,module,errors],replace)); count++;
}
for(const path of JSON.parse(readFileSync('results/files.json'))) check(loadFile(path));
for(const lang of ['js','ts','jsx','tsx']) for(const range of [true,false]) for(const text of [
  '', 'const =','let a=123n; /x/g;', 'const π="😎"; // 中文\nπ++', 'const x="\\uD800";',
  '#!/usr/bin/env node\n"use strict"; foo(1, 2);', 'const x=<p>你好</p>', 'export type T=string',
  'function fn(...args){return [...args]}', 'import {x} from "m";export {x};'
]) check({path:'f.'+lang,text,lang,sourceType:'module'},{range});
console.log(count,hash.digest('hex'));
