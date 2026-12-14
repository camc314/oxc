import {readFileSync} from 'node:fs';
import {loadFile} from './bench/corpus.mjs';
import assert from 'node:assert/strict';
const [n,...versions]=process.argv.slice(2);
const files=JSON.parse(readFileSync('results/files.json')).map(loadFile);
const parsers=await Promise.all(versions.map(async v=>({v,parse:(await import('../builds/'+v+'/src-js/bindings.js')).parseSync})));
for(let i=-1;i<+n;i++){
 for(const p of parsers)Object.assign(p,{cpu:0,wall:0,total:0});
 global.gc();
 let flips=0;
 for(let k=0;k<files.length;k+=32){
  const batch=files.slice(k,k+32);
  let reference;
  for(const p of parsers){
   const out=new Array(batch.length);
   const cpu=process.threadCpuUsage(),t=performance.now();
   for(let j=0;j<batch.length;j++){
    const {path,text,lang,sourceType}=batch[j];
    out[j]=p.parse(path,text,{lang,sourceType});
   }
   p.wall+=performance.now()-t;
   const dt=process.threadCpuUsage(cpu);
   p.cpu+=(dt.user+dt.system)/1000;
   for(let j=0;j<out.length;j++){
    const {program,errors,module,comments}=out[j];
    p.total+=program.length;
    assert.equal(errors.length,0);
    if(reference)assert.ok(reference[j]===program);
    out[j]=program;
   }
   reference=out;
  }
  parsers.reverse();flips++;
 }
 if(flips%2===0)parsers.reverse();
 for(const {v,cpu,wall,total} of parsers)if(i>=0)console.log(v,cpu,wall,i,total);
}
