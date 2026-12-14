import assert from 'node:assert/strict';
const [a,b]=await Promise.all(process.argv.slice(2).map(name=>import('../builds/'+name+'/src-js/index.js')));
let checks=0;
for(const range of [true,false]) for(const experimentalParent of [true,false]) for(const astType of ['js','ts']){
 const options={astType,range,experimentalParent,rawTransfer:true,sourceType:'module'};
 const sources=[
  'outer: for(let π=0;π<4;π++){if(a[π])break outer;else continue outer;}',
  'const obj={get x(){return foo.y},set x(v){bar.x=v}};',
  'const {x: [y], z, ...rest}=o;function f({a}, b=z){return b+a+rest.d}',
  'import {x as alias} from "x";export {alias as y};',
  '/*🌍*/const \\u0061 = 0; const str = {a}; str.\\u0061',
  'const elem=<A name={a.b}>{x.y}</A>;',
  'type Obj<T> = { prop:T };function fn<T>(t:T):Obj<T>{return {prop:t}}',
  'let foo=; const x = ;', 'class C { #x=0; m(){return this.#x}}',
  'a: b: while(x) { if(x()) continue b; break a; }'
 ];
 for(const text of sources){
  const ref=a.parseSync('input.tsx',text,options);
  for(const r of [b.parseSync('input.tsx',text,options),await b.parse('input.tsx',text,options)]){
   assert.deepStrictEqual(r,ref); checks++;
  }
 }
}
console.log({checks});
