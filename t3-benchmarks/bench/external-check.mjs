import {readFileSync} from 'node:fs';
import {loadFile} from './bench/corpus.mjs';
import assert from 'node:assert/strict';
import {setImmediate} from 'node:timers/promises';
const [name]=process.argv.slice(2);
const [binding,api,head]=await Promise.all([name+'/src-js/bindings',name+'/src-js/index','head/src-js/bindings'].map(path=>import('../builds/'+path+'.js')));
const files=JSON.parse(readFileSync('results/files.json')).map(loadFile);
const delayed=[];
let eligible=0,units=0,all=0;
for(const [i,{text,path,lang,sourceType}] of files.entries()){
 const r=binding.parseSync(path,text,{lang,sourceType});
 const json=r.program;
 const expected=head.parseSync(path,text,{lang,sourceType}).program;
 assert.equal(r.program,'');
 assert.ok(json===expected);
 all+=json.length;
 if(json.length>=4096 && !/[^\x00-\x7f]/.test(json)){eligible++;units+=json.length;}
 if(i%43===0)delayed.push({result:api.parseSync(path,text,{lang,sourceType}),expected});
 if(i%256===0){global.gc();await setImmediate();}
}
for(let i=0;i<3;i++){global.gc();await setImmediate();}
for(const {result,expected} of delayed){
 assert.equal(result.program.body.length,JSON.parse(expected).node.body.length);
 assert.equal(result.program,result.program);
}
const chars=['','é','💡','\ud800','\0','漢'];
let tests=0;
for(const n of [0,1,3500,4095,4096,65536,1<<20])for(const ch of chars){
 const text='const foo="'+ch+'a'.repeat(n)+'";';
 const a=head.parseSync('f.ts',text);
 const expected=a.program, errors=a.errors;
 for(const r of [binding.parseSync('f.ts',text),await binding.parse('f.ts',text)]){
  const data=r.program;
  global.gc(); await setImmediate();
  assert.equal(r.program,'');
  assert.ok(data===expected);
  assert.deepStrictEqual(r.errors,errors);
  tests++;
 }
}
console.log({name,eligible,units,all,held:delayed.length,tests});
