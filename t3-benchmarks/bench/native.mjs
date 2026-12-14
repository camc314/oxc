// Isolate source encoding + Rust parser + transfer preparation. No JS AST materialization.
import {readFileSync} from 'node:fs';
import {loadFile} from './bench/corpus.mjs';
const {parseSyncRawImpl,returnBufferToCache}=await import('../builds/'+process.argv[2]+'/src-js/raw-transfer/common.js');
const files=JSON.parse(readFileSync('results/files.json')).map(loadFile);
function parse({path,text,lang,sourceType}){
 parseSyncRawImpl(path,text,{lang,sourceType},returnBufferToCache);
}
for(let i=0;i<128;i++) parse(files[Math.floor(i*files.length/128)]);
global.gc();
const start=performance.now();
for(const file of files) parse(file);
console.log(process.argv[2],performance.now()-start);
