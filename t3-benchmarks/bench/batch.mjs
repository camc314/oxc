import {readFileSync} from 'node:fs';
import {loadFile} from './bench/corpus.mjs';
const [mode,n,...versions]=process.argv.slice(2);
const files=JSON.parse(readFileSync('results/files.json')).map(loadFile);
if (mode==='small') { const tiny=files.filter(f=>f.text.length<=512); files.length=0; for(let i=0;i<200;i++) files.push(...tiny); }
const parsers=[];
for(const v of versions){
 const url='../builds/'+v+'/src-js/';
 const {parseSync}=await import(url+'index.js');
 const {parseSyncRawImpl,returnBufferToCache}=await import(url+'raw-transfer/common.js');
 function parse({path,text,lang,sourceType}) {
  if(mode==='native'){
   parseSyncRawImpl(path,text,{lang,sourceType},returnBufferToCache);
   return 0;
  }
  const r=parseSync(path,text,{lang,sourceType,rawTransfer:mode!=='json'});
  if(r.errors.length)throw Error(path);
  return r.program.body.length;
 }
 for(let i=0;i<128;i++) parse(files[Math.floor(i*files.length/128)]);
 parsers.push({v,parse});
}

for(let i=-2;i<+n;i++){
 for(const p of parsers) Object.assign(p,{cpu:0,wall:0,count:0});
 global.gc();
 const width=64;
 for(let j=0;j<files.length;j+=width){
  const end=Math.min(j+width,files.length);
  for(const p of parsers) {
   const parse=p.parse;
   let count=0;
   const cpu=process.threadCpuUsage();
   const start=performance.now();
   for(let k=j;k<end;k++) count+=parse(files[k]);
   p.wall+=performance.now()-start;
   const diff=process.threadCpuUsage(cpu);
   p.cpu+=(diff.user+diff.system)/1000;
   p.count+=count;
  }
  parsers.reverse();
 }
 if(Math.ceil(files.length/width)%2===0) parsers.reverse();
 for(const {v,cpu,wall,count} of parsers) {
  if(mode!=='native' && count!==(mode==='small'?265400:163777)) throw Error(count);
  if(i>=0) console.log(v,cpu,wall,i);
 }
}
