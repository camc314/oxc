import assert from 'node:assert/strict';
import {parseSyncRawImpl,returnBufferToCache} from '../builds/head/src-js/raw-transfer/common.js';
const variants=await Promise.all(process.argv.slice(2).map(async name=>({
 name,decode:(await import('../builds/'+name+'/src-js/generated/deserialize/js.js')).deserialize
})));
for(const mode of ['late','early','ascii']){
 for(const n of [16,256,4096,65536,524288]){
  const letters='x'.repeat(n);
  const text='/*'+(mode==='early'?'漢':'')+letters+(mode==='late'?'漢':'')+'*/const f = "value";';
  const reps=Math.max(4,Math.min(1500,Math.ceil(524288/n)));
  parseSyncRawImpl('f.js',text,{lang:'js',sourceType:'module',astType:'js'},(buf,s,pos,len)=>{
   try{
    for(let i=-6;i<16;i++){
     for(const {name,decode} of variants){
      const t=performance.now();
      let count=0;
      for(let j=0;j<reps;j++)count+=decode(buf,s,pos,len).program.body.length;
      const elapsed=performance.now()-t;
      assert.equal(count,reps);
      if(i>=0)console.log(name,mode,n,i,elapsed/reps);
     }
     variants.reverse();
    }
   }finally{returnBufferToCache(buf)}
  });
 }
}
