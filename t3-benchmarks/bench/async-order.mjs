// Run pinned to one available CPU so the real async native queue has one slot.
import assert from 'node:assert/strict';
import os from 'node:os';
assert.equal(os.availableParallelism(),1);
const [name]=process.argv.slice(2);
const {parseSync,parse}=await import('../builds/'+name+'/src-js/index.js');
const {parseAsyncRawImpl,returnBufferToCache}=await import('../builds/'+name+'/src-js/raw-transfer/common.js');
const finished=[],buffers=new Set(),pending=[];
function submit(){
 const i=pending.length;
 const p=parseAsyncRawImpl('f.ts','let v='+i+';',{},(buffer,src)=>{
  buffers.add(buffer);
  assert.equal(src,'let v='+i+';');
  finished.push(i);
  returnBufferToCache(buffer);
  if(i<1500&&i%2===0){ submit();submit(); }
  return i;
 });
 pending.push(p);
}
for(let j=0;j<1024;j++)submit();
for(let i=0;i<pending.length;i++)assert.equal(await pending[i],i);
assert.equal(finished.length,2524);
assert.deepEqual(finished,Array.from({length:pending.length},(_,i)=>i));
assert.equal(buffers.size,1);
let checks=0;
for(const count of [0,1,2,3,10,2048,32,1]){
 await Promise.all(Array.from({length:count},async(_,i)=>{
  const text=i%7===0?'let = ;':'const π'+i+' = /🦀/;'+i+'n;';
  const options={lang:'ts',range:Boolean(i%2),experimentalParent:!!(i%3),rawTransfer:true,astType:i%5?'ts':'js'};
  const expected=parseSync('a.ts',text,options);
  const actual=await parse('a.ts',text,options);
  for(const k of ['program','comments','module','errors'])assert.deepStrictEqual(actual[k],expected[k]);
  checks++;
 }));
}
console.log({name,finished:finished.length,buffers:buffers.size,checks});
