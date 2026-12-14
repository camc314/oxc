import assert from 'node:assert/strict';
const [reference,trial]=await Promise.all(process.argv.slice(2).map(async v=>import('../builds/'+v+'/src-js/index.js')));
const [aNative,bNative]=await Promise.all(process.argv.slice(2).map(async v=>(await import('../builds/'+v+'/src-js/bindings.js')).parseSync));
let checked=0,baselineThrows=0;
function program(result){
 try{return {value:result.program}}
 catch(e){if(!(e instanceof SyntaxError))throw e; return {error:e.message}}
}
async function test(source){
 for(const rawTransfer of [true,false]){
  const options={rawTransfer,astType:checked&2?'js':'ts',range:!!(checked&4),showSemanticErrors:!!(checked&8),sourceType:'module'};
  const a=reference.parseSync('f.tsx',source,options);
  const b=checked%29===0?await trial.parse('f.tsx',source,options):trial.parseSync('f.tsx',source,options);
  const before=program(a),after=program(b);
  assert.deepStrictEqual(after,before,source);
  if(before.error){
   assert.equal(rawTransfer,false);
   const expected=aNative('f.tsx',source,options).program;
   assert.ok(bNative('f.tsx',source,options).program===expected,source);
   if(baselineThrows===0)console.log({source,options,error:before.error});
   baselineThrows++;
  }
  for(const k of ['errors','comments','module'])assert.deepStrictEqual(b[k],a[k]);
  checked++;
 }
}
for(const n of [0,1,2,3,4,7,8,13,14,15,16,17,18,29,30,31,32,33,45,46,47,48,49,63,64,65,127,128,129,255,256,511,1024,4095]){
 const id='a$Z_09'.repeat(Math.ceil(n/6)).slice(0,n);
 for(const extra of ['é','ß','𐐀','🦀','\u200c','\u200d','\u00a0','\u2028','\u0301','漢','\0','\ud800','\\u005F','\\u0061','\\u0031','\\u{1f410}','\\x','\\u{','\\uDC00','\\',';','', '\n',' ', '$123_X']){
  for(const s of [id+extra,'const '+id+extra+'=1;', 'foo.'+id+extra+';', 'class C { #'+id+extra+'; get(){return this.#'+id+extra+';} }','<A '+id+extra+'/>']) await test(s);
 }
}
for(const kw of ['do','true','in','class','if','while','debugger','for','function','undefined','super','constructor','let','await','break','continue','async','throw','import','export','const','static','return','using','yield','delete','this','typeof','instanceof','satisfies','as','keyof','namespace','abstract','infer']){
 for(let i=0;i<=32;i++)await test(' '.repeat(i)+kw+';'+kw+'$;'+kw+'0; '+kw+'\\u0061; '+kw);
}
console.log({checked,baselineThrows});
