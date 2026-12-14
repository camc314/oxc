import {readFileSync} from 'node:fs';
import assert from 'node:assert/strict';
import {loadFile} from './bench/corpus.mjs';
import {parseSyncRawImpl,returnBufferToCache,isJsAst} from '../builds/head/src-js/raw-transfer/common.js';
const [n,...versions]=process.argv.slice(2);
const files=JSON.parse(readFileSync('results/files.json')).map(loadFile).filter(({text})=>text.search(/[^\x00-\x7f]/)>=4096);
assert.equal(files.length,664);
let expected;
const variants=await Promise.all(versions.map(async v=>{
 const load=async t=>(await import('../builds/'+v+'/src-js/generated/deserialize/'+t+'.js')).deserialize;
 return {v,js:await load('js'),ts:await load('ts')};
}));
function measure(buffer,text,pos,len) {
 const isJs=isJsAst(buffer);
 for(const p of variants){
  const decode=isJs?p.js:p.ts;
  const cpu=process.threadCpuUsage(),t=performance.now();
  const data=decode(buffer,text,pos,len);
  p.wall+=performance.now()-t;
  const dt=process.threadCpuUsage(cpu);
  p.cpu+=(dt.user+dt.system)/1000;
  assert.equal(data.errors.length,0);
  p.count+=data.program.body.length;
 }
 variants.reverse();
 returnBufferToCache(buffer);
}
for(let i=-2;i<+n;i++){
 for(const p of variants)Object.assign(p,{cpu:0,wall:0,count:0});
 global.gc();
 for(const {path,text,sourceType,lang} of files)parseSyncRawImpl(path,text,{lang,sourceType},measure);
 if(files.length%2===0)variants.reverse();
 for(const {v,cpu,wall,count} of variants) {
  expected??=count;
  assert.ok(expected>0);
  assert.equal(count,expected);
  if(i>=0)console.log(v,cpu,wall,i,count);
 }
}
