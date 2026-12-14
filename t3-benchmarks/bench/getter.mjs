import {readFileSync} from 'node:fs';
import {loadFile} from './bench/corpus.mjs';
import assert from 'node:assert/strict';
const [n,...versions]=process.argv.slice(2);
const files=JSON.parse(readFileSync('results/files.json')).map(loadFile);
const parsers=await Promise.all(versions.map(async v=>({v,parse:(await import('../builds/'+v+'/src-js/bindings.js')).parseSync})));
function measure(p,start,end,reference){
 const results=[];
 for(let k=start;k<end;k++){
  const {path,text,lang,sourceType}=files[k];
  const r=p.parse(path,text,{lang,sourceType});
  assert.equal(r.errors.length,0);
  void r.module;void r.comments;
  results.push(r);
 }
 const programs=new Array(results.length);
 const cpu=process.threadCpuUsage(),t=performance.now();
 for(let k=0;k<results.length;k++)programs[k]=results[k].program;
 p.wall+=performance.now()-t;
 const diff=process.threadCpuUsage(cpu);
 p.cpu+=(diff.user+diff.system)/1000;
 for(let k=0;k<results.length;k++){
  const json=programs[k];
  p.total+=json.length;
  assert.equal(results[k].program,'');
  if(reference)assert.ok(json===reference[k],files[start+k].path);
 }
 return programs;
}
for(let i=-1;i<+n;i++){
 for(const p of parsers)Object.assign(p,{wall:0,cpu:0,total:0});
 global.gc();
 let flips=0;
 for(let k=0;k<files.length;k+=32){
  let ref;
  for(const p of parsers)ref=measure(p,k,Math.min(k+32,files.length),ref);
  parsers.reverse();flips++;
 }
 if(flips%2===0)parsers.reverse();
 for(const {v,cpu,wall,total} of parsers)if(i>=0)console.log(v,cpu,wall,i,total);
}
