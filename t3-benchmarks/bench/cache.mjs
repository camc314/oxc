import assert from "node:assert/strict";
const variants=[];
for (const version of ["head","timer"]) {
 const {prepareRaw,returnBufferToCache}=await import('../builds/'+version+'/src-js/raw-transfer/common.js');
 const code="export const answer = 42;";
 const test=()=>{
   for(let i=0;i<100000;i++){
     const {buffer,sourceByteLen}=prepareRaw(code,true);
     assert.equal(sourceByteLen,code.length);
     returnBufferToCache(buffer);
   }
 };
 variants.push({version,test});
}
for(let i=-3;i<16;i++){
 for(const {version,test} of variants){
  global.gc();
  const start=performance.now();
  test();
  if(i>=0) console.log(version,performance.now()-start);
 }
 variants.reverse();
}
