import assert from 'node:assert/strict';
const parsers=await Promise.all(process.argv.slice(2).map(async name=>{
 const {parseSync}=await import('../builds/'+name+'/src-js/index.js');
 const {parseSyncRawImpl,returnBufferToCache}=await import('../builds/'+name+'/src-js/raw-transfer/common.js');
 return {name,parseSync,parseSyncRawImpl,returnBufferToCache};
}));
const options={rawTransfer:true,sourceType:'module',lang:'js'};
for(const n of [1,16,64,512,2048]){
 const names=Array.from({length:n},(_,i)=>'x'+i);
 for(const [mode,text] of [
 ['separate',names.map(x=>'export var '+x+';').join('')],
 ['single','export var '+names.join(',')+';'],
 ['mixed','export * from "pkg";'+names.map(x=>'export var '+x+';').join('')],
 ]){
  const count=Math.max(1,Math.floor(4096/n));
  const ref=parsers[0].parseSync('x.js',text,options);
  assert.equal(ref.errors.length,0);
  for(const p of parsers){
   const r=p.parseSync('x.js',text,options);
   assert.deepEqual(r.module,ref.module);assert.deepEqual(r.program,ref.program);
   assert.equal(r.errors.length,0);
  }
  for(let i=-2;i<12;i++){
   for(const {name,parseSyncRawImpl,returnBufferToCache} of parsers){
    global.gc();
    const start=performance.now();
    for(let j=0;j<count;j++)parseSyncRawImpl('x.js',text,options,returnBufferToCache);
    if(i>=0)console.log(name,mode,n,i,(performance.now()-start)/count);
   }
   parsers.reverse();
  }
 }
}
