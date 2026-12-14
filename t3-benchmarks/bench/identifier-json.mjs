import assert from 'node:assert/strict';
const parsers=await Promise.all(process.argv.slice(2).map(async name=>({
 name,native:(await import('../builds/'+name+'/src-js/bindings.js')).parseSync,
 api:await import('../builds/'+name+'/src-js/index.js')
})));
const probes=[
 'label:for(let x=0;x<2;x++)if(x)continue label;else break label;',
 'let \\u0061=1; a.\\u{62};const 北京=π=>π.ß;',
 'let 𐐀 = 23; class C extends B { #n=1; async *m(x){yield x.#n} }',
 "export { a as x, b } from 'lib'; import {a as foo} from 'x';",
 'const obj = {foo,bar:baz, m<T>(a:T){return a}};',
 'type Pair<A,B> = {a:A,b:B}; class C { constructor(public x:number){} }',
 'function f(@dec x?:string,...xs:any[]){return {x,xs}}',
 '({foo:x, z=1n, ...rest} = o); const a=[/a/,x,12345n];',
 'export default class A<T> { foo!:T; bar?: T }',
 'let x: typeof obj.prop = thing;const el=<div id={id}>{x}</div>;',
 'const foo = ;', 'let foo = (x + x + ', 'let \\u0022=0;','foo.\\uD800;',
 'foo.x;'.repeat(20)+'let x = {id:1n, regex:/abc/g, name:"foo"};',
];
let checked=0;
for(const source of probes)for(const range of [false,true])for(const astType of ['js','ts'])for(const showSemanticErrors of [true,false]){
 const opts={lang:'tsx',sourceType:'module',range,astType,showSemanticErrors};
 const [p,q]=parsers;
 const a=p.native('x.tsx',source,opts), b=q.native('x.tsx',source,opts);
 assert.equal(a.program,b.program);
 assert.equal(b.program,'');
 const ref=p.api.parseSync('x.tsx',source,opts);
 for(const actual of [q.api.parseSync('x.tsx',source,opts),await q.api.parse('x.tsx',source,opts)]){
  for(const k of ['program','module','comments','errors'])assert.deepStrictEqual(actual[k],ref[k]);
  checked++;
 }
}
console.error({checked});
for(const n of [32,512,4096])for(const variant of ['js','ts','ts-range','literal']){
 const opts={lang:'js',astType:variant==='js'?'js':'ts',range:variant==='ts-range'};
 const text='['+Array.from({length:n},(_,i)=>variant==='literal'?String(i):'x'+i+'.prop').join(',')+'];';
 const count=Math.ceil(4096/n);
 const [p,q]=parsers;
 const ref=p.native('x.js',text,opts);
 assert.equal(ref.errors.length,0);
 assert.equal(ref.program,q.native('x.js',text,opts).program);
 for(let i=-3;i<16;i++){
  for(const {name,native} of parsers){
   global.gc();
   const results=Array(count);
   const start=performance.now();
   for(let j=0;j<count;j++)results[j]=native('x.js',text,opts);
   const elapsed=(performance.now()-start)/count;
   for(const {program,module,errors,comments} of results){
    assert.ok(program.length>0 && module.staticImports.length===0);
    assert.equal(errors.length+comments.length,0);
   }
   if(i>=0)console.log(name,variant,n,i,elapsed);
  }
  parsers.reverse();
 }
}
