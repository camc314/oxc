import {readFileSync} from 'node:fs';
import {loadFile} from './bench/corpus.mjs';
import assert from 'node:assert/strict';
const [a,b]=await Promise.all(process.argv.slice(2).map(async v=>import('../builds/'+v+'/src-js/index.js')));
const counts={call:0,callMember:0,member:0,memberIdentifier:0};
function walk(o){
 if(!o||typeof o!=='object')return;
 if(Array.isArray(o)){for(const v of o)walk(v);return}
 if(o.type==='CallExpression'){
  counts.call++;
  if(o.callee.type==='MemberExpression'&&!o.callee.computed&&o.callee.property.type==='Identifier')counts.callMember++;
 }
 if(o.type==='MemberExpression'&&!o.computed&&o.property.type==='Identifier'){
  counts.member++;
  if(o.object.type==='Identifier')counts.memberIdentifier++;
 }
 for(const k in o)walk(o[k]);
}
for(const path of JSON.parse(readFileSync('results/files.json'))){
 const {text,lang,sourceType}=loadFile(path);
 walk(a.parseSync(path,text,{lang,sourceType,rawTransfer:true}).program);
}
let checks=0;
for(const astType of ['js','ts'])for(const range of [true,false])for(const experimentalParent of [true,false]){
 const options={astType,range,experimentalParent,rawTransfer:true};
 for(const source of [
  'foo.bar().baz();a.b.c(d).e.f.g();','π.β.γ(🦊);','a.\\u0062(); a?.b?.(); (x?.m)();',
  'foo.bar<string>(1).prop;fn<T>()?.x.y;','this.name.call(this);class A extends B { #fn; a(){super.a();this.#fn();} }',
  'fn(1);fn();f.call(obj);f().b().c; obj[k]();','(new X()).y.z(1);',
  'const view=<C x={f().p}>{a.b.c()}</C>;', 'const {a:x,y}=foo.bar();',
  'import("x").then(f);(x=>x())(f);','foo.(); a. ;', 'unknown<X>.z();',
  'a'+'.b'.repeat(220)+'();','f'+'.g()'.repeat(220)+';'
 ]){
  const expected=a.parseSync('t.tsx',source,options);
  for(const actual of [b.parseSync('t.tsx',source,options),await b.parse('t.tsx',source,options)]){
   assert.deepStrictEqual(actual,expected);checks++;
  }
 }
}
console.log({counts,checks});
