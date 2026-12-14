import {readFileSync} from 'node:fs';
import {loadFile} from './bench/corpus.mjs';
const {parseSync}=await import('../builds/'+process.argv[2]+'/src-js/index.js');
const files=JSON.parse(readFileSync('results/files.json')).map(loadFile).filter(f=>f.text.length<=512);
function pass(){
 let count=0;
 for(const {path,text,lang,sourceType} of files){
  const result=parseSync(path,text,{lang,sourceType,rawTransfer:true});
  if(result.errors.length)throw new Error(path);
  count+=result.program.body.length;
 }
 return count;
}
for(let i=0;i<8;i++)pass();
global.gc();
let count=0;
const start=performance.now();
for(let i=0;i<200;i++) count+=pass();
console.log(process.argv[2],performance.now()-start,files.length,count);
