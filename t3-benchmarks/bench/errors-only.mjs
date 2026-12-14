// Test synchronous callers that discard the AST and never yield between files.
import assert from 'node:assert/strict';
import {readFileSync} from 'node:fs';
import {setImmediate} from 'node:timers/promises';
import {loadFile} from './bench/corpus.mjs';
const [name]=process.argv.slice(2);
const {parseSync}=await import('../builds/'+name+'/src-js/index.js');
const files=JSON.parse(readFileSync('results/files.json')).map(loadFile);
function log(stage){
 console.log(JSON.stringify({name,stage,peakKiB:process.resourceUsage().maxRSS,...process.memoryUsage()}));
}
global.gc();
log('start');
for(let i=1;i<=2;i++){
 for(const {path,text,lang,sourceType} of files)assert.equal(parseSync(path,text,{lang,sourceType}).errors.length,0);
 log('pass-'+i);
 if(process.memoryUsage.rss()>2*1024**3)break;
}
for(let i=0;i<4;i++){global.gc();await setImmediate();}
log('after-gc');
