// Compare the two generated Oxlint readers on the same TS raw buffer.
// The shared program starts at the same offset in RawTransferData.
// External plug-in getters (comments, tokens, loc) are outside this probe.
import assert from 'node:assert/strict';
import {readFileSync} from 'node:fs';
import {loadFile} from './bench/corpus.mjs';
import {parseSyncRawImpl,returnBufferToCache} from '../builds/head/src-js/raw-transfer/common.js';
const [ref='oxc',trial='nofix']=process.argv.slice(2);
async function reader(name){
 const path='../'+name+'/apps/oxlint/src-js/generated/deserialize.js';
 const file=readFileSync(path,'utf8');
 const imports=file.match(/^import .*$/gm);
 assert.equal(imports.length,3);
 const src=file.replace(/^import .*$/gm,'');
 return (await import('data:text/javascript;base64,'+Buffer.from(src).toString('base64'))).deserializeProgramOnly;
}
const [before,after]=await Promise.all([reader(ref),reader(trial)]);
let files=0,nodes=0,parents=0,statements=0,matchedMembers=0,matchedCalls=0;
function sameGraph(a,b){
 const seen=new Map(),reverse=new Map();
 const pairs=[[a,b]];
 while(pairs.length){
  const [x,y]=pairs.pop();
  if(x===null||typeof x!=='object'){
   assert.ok(Object.is(x,y));
   continue;
  }
  if(seen.has(x)){
   assert.ok(seen.get(x)===y);
   continue;
  }
  assert.ok(y!==null&&typeof y==='object'&&!reverse.has(y));
  seen.set(x,y);reverse.set(y,x);
  assert.equal(Array.isArray(x),Array.isArray(y));
  if(x instanceof RegExp)assert.deepStrictEqual(x,y);
  if(x.type){
   nodes++;
   if(x.type==='MemberExpression'&&!x.computed&&x.object.type==='Identifier')matchedMembers++;
   if(x.type==='CallExpression'&&x.callee.type==='MemberExpression'&&!x.callee.computed)matchedCalls++;
  }
  const keys=Object.keys(x),other=Object.keys(y);
  assert.equal(keys.length,other.length);
  for(let i=0;i<keys.length;i++){
   const k=keys[i];assert.equal(k,other[i]);
   if(x===a&&(k==='tokens'||k==='comments')){
    assert.ok(Object.getOwnPropertyDescriptor(y,k).get);
    continue;
   }
   if(k==='parent')parents++;
   pairs.push([x[k],y[k]]);
  }
 }
}
for(const path of JSON.parse(readFileSync('results/files.json'))){
 const {text,lang,sourceType}=loadFile(path);
 parseSyncRawImpl(path,text,{lang,sourceType,astType:'ts',range:true},(buffer,s,pos,len)=>{
  try{
   const a=before(buffer,s,pos,len),b=after(buffer,s,pos,len);
   assert.equal(a.type,'Program');
   sameGraph(a,b);
   statements+=a.body.length;files++;
  }finally{ returnBufferToCache(buffer); }
 });
}
assert.equal(files,8662);
assert.equal(statements,163777);
assert.ok(matchedMembers>0&&matchedCalls>0);
console.log({files,nodes,parents,statements,matchedMembers,matchedCalls});
