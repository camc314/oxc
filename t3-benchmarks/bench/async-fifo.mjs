// Use isolated processes to avoid cross-run state. Keep input order and all body counts.
import {readFileSync} from 'node:fs';
import {loadFile} from './bench/corpus.mjs';
import assert from 'node:assert/strict';
const [name,mode]=process.argv.slice(2);
const {parse}=await import('../builds/'+name+'/src-js/index.js');
const files=mode==='t3'?JSON.parse(readFileSync('results/files.json')).map(loadFile)
 :Array.from({length:Number(mode)},(_,i)=>({path:i+'.js',lang:'js',sourceType:'module',text:'let x='+i+';'}));
async function run(f){
 const {path,text,lang,sourceType}=f;
 const out=await parse(path,text,{lang,sourceType,rawTransfer:true});
 assert.equal(out.errors.length,0);
 const body=out.program.body;
 if(mode!=='t3') assert.equal(body[0].declarations[0].init.value,parseInt(path,10));
 return body.length;
}
await Promise.all(Array.from({length:128},(_,i)=>run(files[Math.floor(i*files.length/128)])));
global.gc();
const start=performance.now();
const counts=await Promise.all(files.map(run));
const wall=performance.now()-start;
const total=counts.reduce((a,b)=>a+b,0);
assert.equal(total,mode==='t3'?163777:files.length);
console.log(name,mode,files.length,process.env.ROUND,wall,total,process.resourceUsage().maxRSS);
