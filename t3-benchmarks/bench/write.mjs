import assert from 'node:assert/strict';
import {readFileSync} from 'node:fs';
import {loadFile} from './bench/corpus.mjs';
const files=JSON.parse(readFileSync('results/files.json')).map(p=>loadFile(p).text);
const variants=[];
for(const version of ['head','writer']){
 const {prepareRaw,returnBufferToCache}=await import('../builds/'+version+'/src-js/raw-transfer/common.js');
 for(const s of ['','\0','💃\ud800\u0000','\udfff','Жé','漢'.repeat(512*1024)]) {
  const {buffer,sourceStartPos,sourceByteLen}=prepareRaw(s);
  assert.deepEqual([...buffer.subarray(sourceStartPos,sourceStartPos+sourceByteLen)],[...new TextEncoder().encode(s)]);
  returnBufferToCache(buffer);
 }
 variants.push({version,run(){
  let bytes=0;
  for(const text of files){
   const {buffer,sourceByteLen}=prepareRaw(text);
   bytes+=sourceByteLen;
   returnBufferToCache(buffer);
  }
  assert.equal(bytes,94283665);
 }});
}
for(let i=-3;i<24;i++){
 for(const {version,run} of variants){
  global.gc();
  const start=performance.now();
  run();
  if(i>=0) console.log(version,performance.now()-start);
 }
 variants.reverse();
}
