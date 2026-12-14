// Linux only. Hold the sole libuv worker while every source is queued.
// This measures outstanding allocations, without racing worker completion.
import assert from 'node:assert/strict';
import {execFileSync} from 'node:child_process';
import {mkdtempSync, openSync, readFileSync, unlinkSync, rmdirSync, closeSync} from 'node:fs';
import {open} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import {loadFile} from './bench/corpus.mjs';
const [name,n]=process.argv.slice(2);
if(name==='census'){
 const files=JSON.parse(readFileSync('results/files.json'));
 let total=0,eligible=0,exact=0,reserved=0;
 const waste=[];
 for(const path of files){
  const {text}=loadFile(path);
  const size=Buffer.byteLength(text);
  total+=size;
  if(text.length>65536)continue;
  eligible++;
  exact+=size;
  const bound=3*text.length;
  assert.ok(bound>=size);
  waste.push(bound-size);
  reserved+=bound;
 }
 waste.sort((a,b)=>a-b);
 console.log(JSON.stringify({files:files.length,total,eligible,exact,reserved,excess:reserved-exact,median:waste[Math.floor(eligible/2)],p95:waste[Math.floor(eligible*0.95)],max:waste.at(-1)}));
}else{
 assert.equal(process.env.UV_THREADPOOL_SIZE,'1');
 const {parse}=await import('../builds/'+name+'/src-js/index.js');
 const jobs=512;
 const text=' '.repeat(+n-2)+'x;';
 function memory(){
  const data=readFileSync('/proc/self/status','utf8');
  return Object.fromEntries(['VmRSS','VmSize'].map(key=>[key,Number(data.match(new RegExp(key+':\\s+(\\d+) kB'))[1])]));
 }
 const dir=mkdtempSync(join(tmpdir(),'oxc-queue-'));
 const fifo=join(dir,'gate');
 execFileSync('mkfifo',[fifo]);
 const gate=open(fifo,'r');
 const pending=[];
 global.gc();
 const initial=memory();
 try{
  for(let i=0;i<jobs;i++)pending.push(parse('f.ts',text));
  const queued=memory();
  console.log(JSON.stringify({name,n:+n,jobs,initial,queued,rssKiB:queued.VmRSS-initial.VmRSS,virtualKiB:queued.VmSize-initial.VmSize}));
 }finally{
  const fd=openSync(fifo,'r+');
  const reader=await gate;
  closeSync(fd);
  await reader.close();
  unlinkSync(fifo);
  rmdirSync(dir);
 }
 for(const result of await Promise.all(pending)){
  assert.equal(result.errors.length,0);
  assert.equal(result.program.body.length,1);
  assert.equal(result.program.body[0].start,+n-2);
 }
}
