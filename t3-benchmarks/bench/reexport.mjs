import assert from 'node:assert/strict';
const parsers=await Promise.all(process.argv.slice(2).map(async name=>{
 const {parseSync}=await import('../builds/'+name+'/src-js/index.js');
 const {parseSyncRawImpl,returnBufferToCache}=await import('../builds/'+name+'/src-js/raw-transfer/common.js');
 return {name,parseSync,parseSyncRawImpl,returnBufferToCache};
}));
const options={rawTransfer:true,sourceType:'module',lang:'js'};
function generate(n,mode){
 const names=Array.from({length:n},(_,i)=>'x'+i);
 const local=names.map(x=>'y'+x);
 const imports='import {'+names.join(',')+'} from "x";';
 const exported=mode==='local'?local:names;
 return imports+(mode==='local'?'var '+local.join(',')+';':'')+'export {'+exported.join(',')+'};';
}
for(const n of [16,32,64,128,512,2048,4096]){
 for(const mode of ['local','import']){
  const text=generate(n,mode);
  const count=Math.max(1,Math.floor(8192/n));
  for(const rawTransfer of [false,true]){
   const reference=parsers[0].parseSync('x.js',text,{...options,rawTransfer});
   assert.equal(reference.errors.length,0);
   for(const p of parsers){
    const result=p.parseSync('x.js',text,{...options,rawTransfer});
    assert.deepEqual(result.module,reference.module); assert.deepEqual(result.program,reference.program);
    assert.equal(result.errors.length,0);
   }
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
for(const repeat of [31,32,33,1000]){
 const more=Array.from({length:repeat},(_,i)=>'a'+i).join(',');
 const source=`import {x} from "first"; import {x} from "second"; import {${more}} from "third"; export {x,${more}};`;
 for(const rawTransfer of [false,true]){
  const results=parsers.map(({parseSync})=>parseSync('dup.js',source,{rawTransfer}).module);
  for(const result of results){
   assert.deepEqual(result,results[0]);
   assert.equal(result.staticExports[0].entries[0].moduleRequest.value,'first');
  }
 }
}
