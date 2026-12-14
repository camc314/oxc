import {readFileSync} from 'node:fs';
import assert from 'node:assert/strict';
import {loadFile} from './bench/corpus.mjs';
import {parseSyncRawImpl,returnBufferToCache,isJsAst} from '../builds/tokenmain/src-js/raw-transfer/common.js';
const [n,expected,...versions]=process.argv.slice(2);
const files=JSON.parse(readFileSync('results/files.json')).map(loadFile);
const variants=await Promise.all(versions.map(async v=>({v,decode:(await import('../builds/'+v+'/src-js/raw-transfer/token-probe.js')).deserializeTokens})));
function measure(buffer,text) {
 const isJs=isJsAst(buffer);
 for(const p of variants){
  const cpu=process.threadCpuUsage(),t=performance.now();
  const tokens=p.decode(buffer,text,isJs);
  p.wall+=performance.now()-t;
  const dt=process.threadCpuUsage(cpu);
  p.cpu+=(dt.user+dt.system)/1000;
  p.count+=tokens.length;
 }
 variants.reverse();
 returnBufferToCache(buffer);
}
for(let i=-2;i<+n;i++){
 for(const p of variants)Object.assign(p,{cpu:0,wall:0,count:0});
 global.gc();
 for(const {path,text,sourceType,lang} of files)parseSyncRawImpl(path,text,{lang,sourceType,experimentalTokens:true},measure);
 if(files.length%2===0)variants.reverse();
 for(const {v,cpu,wall,count} of variants) {
  assert.equal(count,+expected);
  if(i>=0)console.log(v,cpu,wall,i,count);
 }
}
