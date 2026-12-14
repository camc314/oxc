import {readFileSync} from 'node:fs';
import {loadFile} from './bench/corpus.mjs';
const [mode,n,...versions]=process.argv.slice(2);
const files=JSON.parse(readFileSync('results/files.json')).map(loadFile);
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
  const r=parseSync(path,text,{lang,sourceType,rawTransfer:mode==='raw'});
  if(r.errors.length)throw Error(path);
  return r.program.body.length;
 }
 for(let i=0;i<128;i++) parse(files[Math.floor(i*files.length/128)]);
 parsers.push({v,parse});
}
for(let i=-2;i<+n;i++){
 for(const {v,parse} of parsers){
  global.gc();
  const start=performance.now();
  let statements=0;
  for(const f of files) statements+=parse(f);
  const elapsed=performance.now()-start;
  if(mode!=='native' && statements!==163777) throw Error(statements);
  if(i>=0) console.log(v,elapsed);
 }
 parsers.reverse();
}
