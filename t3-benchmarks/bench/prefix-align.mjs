// Exercise the exact generated helper independently of the AST shape or host buffer alignment.
import assert from 'node:assert/strict';
import {readdirSync,readFileSync} from 'node:fs';
const root=process.argv[2]||'../nullwords';
const folder=root+'/napi/parser/src-js/generated/deserialize';
const files=readdirSync(folder).filter(f=>f.endsWith('.js')).map(f=>folder+'/'+f);
files.push(root+'/apps/oxlint/src-js/generated/deserialize.js');
const bodies=new Set(files.map(f=>readFileSync(f,'utf8').match(/function findFirstNonAscii\(i, end\) \{[^]*?\n\}/)[0]));
assert.equal(files.length,9);
assert.equal(bodies.size,1);
const buffer=new ArrayBuffer(128);
const bytes=new Uint8Array(buffer);
let from=0,to=0,count=0,loads=0;
function guard(view){
 const width=view.BYTES_PER_ELEMENT;
 return new Proxy(view,{get(target,k){
   const i=+k*width;
   assert.ok(i>=from&&i+width<=to);
   loads++;
   return target[k];
 }});
}
const scan=Function('uint8','int32',bodies.values().next().value+'\nreturn findFirstNonAscii;')(guard(bytes),guard(new Int32Array(buffer)));
for(from=0;from<8;from++)for(to=from;to<=from+96;to++){
 for(let first=from;first<=to;first++){
  bytes.fill(255);
  bytes.fill(127,from,first);
  if(first<to)bytes[first]=128;
  assert.equal(scan(from,to),first);
  count++;
 }
}
console.log({identicalHelpers:files.length,checks:count,boundedLoads:loads});
