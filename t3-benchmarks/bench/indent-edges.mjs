import assert from 'node:assert/strict';
const [a,b]=await Promise.all(process.argv.slice(2).map(async v=>import('../builds/'+v+'/src-js/index.js')));
let checked=0;
for (const n of [0,1,2,3,4,5,6,7,8,9,14,15,16,17,20,23,24,25,31,32,33,63,64,65,100,255,4095]){
 for (const eol of ['\n','\r','\r\n'])for (const extra of ['','\t','\t  ','\r','\n','\u00a0','\u2028','\u2029','\ufeff','/*hi*/','// hi\n  ']){
  const head='x=0;'+eol+' '.repeat(n)+extra;
  for (const suffix of ['','π++;','a?.b','"hello"','if (x) {}','🦀','\0x;','//end','_x_','𐐀;']){
   const source=head+suffix;
   const options={rawTransfer:!!(checked&1),range:!!(checked&2),astType:checked&4?'ts':'js'};
   const before=a.parseSync('t.tsx',source,options);
   const after=checked%17===0?await b.parse('t.tsx',source,options):b.parseSync('t.tsx',source,options);
   for(const key of ['errors','program','comments','module'])assert.deepStrictEqual(after[key],before[key]);
   checked++;
  }
 }
}
console.log({checked});
