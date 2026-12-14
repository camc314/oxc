import assert from 'node:assert/strict';
import {parseSyncRawImpl,returnBufferToCache} from '../builds/head/src-js/raw-transfer/common.js';
const readers=await Promise.all(process.argv.slice(2).map(async v=>({
 v,decode:(await import('../builds/'+v+'/src-js/generated/deserialize/ts.js')).deserialize
})));
for(const [label,src] of [['member','foo.bar;'],['method','foo.bar();'],['chain','foo.bar().baz().qux;'],['computed','foo[bar]();'],['call','foo();']]){
 const n=4096;
 parseSyncRawImpl('test.ts',src.repeat(n),{lang:'ts',sourceType:'module'},(buffer,text,pos,len)=>{
  const [a,b]=readers.map(p=>p.decode(buffer,text,pos,len));
  assert.deepStrictEqual(a,b);
  for(let round=-10;round<24;round++){
   global.gc();
   for(const {v,decode} of readers){
    const start=performance.now();
    const data=decode(buffer,text,pos,len);
    const elapsed=performance.now()-start;
    assert.equal(data.errors.length,0);
    assert.equal(data.program.body.length,n);
    if(round>=0)console.log(v,label,n,round,elapsed);
   }
   readers.reverse();
  }
  returnBufferToCache(buffer);
 });
}
