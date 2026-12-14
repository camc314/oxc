import assert from 'node:assert/strict';
const versions=await Promise.all(process.argv.slice(2).map(async name=>({
 name,native:(await import('../builds/'+name+'/src-js/bindings.js')).parseSync,
 api:await import('../builds/'+name+'/src-js/index.js')
})));
let checked=0;
const [p,q]=versions;
const opts={lang:'ts',sourceType:'module',range:true};
for(const size of [0,1,2,8,127,1024,65533,65534,65535,65536,65537,65538,131072,1048576]){
 for(const ch of [' ','é','\u0000','\uFEFF','☀','漢','𐐀','\ud800','\udfff','\u2028']){
  const prefix='/*',suffix='*/let x=0n; /abc/;';
  const text=size<(prefix.length+suffix.length)?' '.repeat(size):
   prefix+ch.repeat(Math.ceil((size-prefix.length-suffix.length)/ch.length)).slice(0,size-prefix.length-suffix.length)+suffix;
  assert.equal(text.length,size);
  const expected=p.api.parseSync('f.ts',text,opts);
  for(const actual of [q.api.parseSync('f.ts',text,opts),await q.api.parse('f.ts',text,opts)]){
   for(const k of ['comments','errors','module','program'])assert.deepStrictEqual(actual[k],expected[k]);
   checked++;
  }
 }
}
for(const val of [null,undefined,12,false,[],{},new String('let x=1')]){
 const attempt=v=>{try{const result=v.native('f.ts',val,opts);return result.program;}catch(e){return [e.constructor.name,e.code,e.message];}};
 assert.deepStrictEqual(attempt(p),attempt(q));checked++;
}
console.error({checked});
for(const n of [128,2048,16384,65536,131072])for(const [key,ch] of [['ascii','x'],['mixed','π'],['bmp','漢'],['pad',' ']]){
 const text=key==='pad'?' '.repeat(n):'/*'+(key==='mixed'?'x'.repeat(n-5)+ch:ch.repeat(n-4))+'*/';
 assert.equal(text.length,n);
 const count=Math.max(4,Math.min(512,Math.ceil(262144/n)));
 for(let i=-3;i<16;i++){
  for(const {name,native} of versions){
   const ret=Array(count);
   global.gc();
   const t=performance.now();
   for(let j=0;j<count;j++)ret[j]=native('f.ts',text,opts);
   const elapsed=(performance.now()-t)/count;
   for(const r of ret){
    assert.equal(r.errors.length,0);
    assert.equal(r.comments.length,key==='pad'?0:1);
    assert.ok(r.program.length>0);
    void r.module;
   }
   if(i>=0)console.log(name,key,n,i,elapsed);
  }
  versions.reverse();
 }
}
