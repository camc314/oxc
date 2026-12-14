import assert from 'node:assert/strict';
const parsers=await Promise.all(process.argv.slice(2).map(async name=>({
 name,native:(await import('../builds/'+name+'/src-js/bindings.js')).parseSync,
 api:await import('../builds/'+name+'/src-js/index.js')
})));
const options={sourceType:'module',lang:'js'};
let cases=0;
for(const text of [
 "export * from 'pkg';export {a as x} from 'pkg';export * as b from 'b';",
 "export {a,b as c} from 'pkg';export {a as d} from 'pkg';",
 "export const x=2,y=3; export {x as a,x as b};",
 "import {a} from 'a';const b=0;export {b,a,b as c};",
 "import {a} from 'a';export {a};export * from 'π';export const x = 1;",
 "export type {T,U} from 'π';export type {W} from 'b';",
 "export {type T,U} from 'a';export namespace X {export const π = 1;}",
 "export = foo;","export default function(){}","export {a as x};export {b as x};",
 "export * from 'a';export * from 'a';","export { x as '🪼' } from 'm';",
 "export let =;","export {x}; const x=0; export {x as x2};",''
]){
 for(const range of [false,true])for(const astType of ['ts','js']){
  const opts={range,astType,sourceType:'unambiguous',showSemanticErrors:true};
  const ref=parsers[0].api.parseSync('x.ts',text,opts);
  for(const p of parsers.slice(1))for(const alt of [p.api.parseSync('x.ts',text,opts),await p.api.parse('x.ts',text,opts)]){
   for(const k of ['module','comments','errors','program'])assert.deepEqual(alt[k],ref[k]);
   cases++;
  }
 }
}
console.error('export edge cases verified',cases);
for(const n of [16,128,512,2048]){
 const names=Array.from({length:n},(_,i)=>'x'+i);
 for(const [mode,text] of [
 ['separate',names.map(x=>'export var '+x+';').join('')],
 ['single','export var '+names.join(',')+';'],
 ['indirect',names.map(x=>"export {"+x+"} from 'a';").join('')],
 ['star',names.map(x=>"export * from '"+x+"';").join('')],
 ['mixed','export * from "pkg";'+names.map(x=>'export var '+x+';').join('')]
 ]){
  const count=Math.min(64,Math.max(1,Math.floor(2048/n)));
  const ref=parsers[0].api.parseSync('x.js',text,options);
  assert.equal(ref.errors.length,0);
  for(const p of parsers){
   const r=p.api.parseSync('x.js',text,options);
   assert.deepEqual(r.module,ref.module);assert.deepEqual(r.program,ref.program);
   assert.equal(r.errors.length,0);
  }
  for(let i=-2;i<16;i++){
   for(const {name,native} of parsers){
    global.gc();
    const results=Array(count);
    const start=performance.now();
    for(let j=0;j<count;j++)results[j]=native('x.js',text,options);
    const elapsed=(performance.now()-start)/count;
    for(const {program,module,errors,comments} of results){
     assert(program.length>0);assert.equal(module.staticExports.length,ref.module.staticExports.length);
     assert.equal(errors.length+comments.length,0);
    }
    if(i>=0)console.log(name,mode,n,i,elapsed);
   }
   parsers.reverse();
  }
 }
}
