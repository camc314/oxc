import {strict as assert} from 'node:assert';
const names=process.argv.slice(2);
const parsers=await Promise.all(names.map(async name=>import('../builds/'+name+'/src-js/index.js')));
let cases=0;
for(const value of ['\0\x7f','\uFEFF\uFEFFé','\u0100Ж','汉语🧑‍💻','\ud800','\\udfff','\u2028\u2029','\\u{1f4a1}']){
 for(const n of [0,31,8192,8193,65536,8*1024*1024]){
  const text='"'+value+'a'.repeat(n)+'";'+(n<8*1024*1024?'const x = 1000n; const r = /𐀀/u;':'');
  const opt={sourceType:'module',lang:'js',range:true};
  const ref=parsers[0].parseSync('x.js',text,opt);
  for(const p of parsers.slice(1)){
   for(const actual of [p.parseSync('x.js',text,opt),await p.parse('x.js',text,opt)]){
    assert.deepEqual(actual.program,ref.program);
    assert.deepEqual(actual.module,ref.module);
    assert.deepEqual(actual.comments,ref.comments);
    assert.deepEqual(actual.errors,ref.errors);
    assert.equal(actual.program,actual.program);
    cases++;
   }
  }
 }
}
console.log(cases,'Unicode and boundary outputs matched including async');
