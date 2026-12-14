import assert from 'node:assert/strict';
const [a,b]=await Promise.all(process.argv.slice(2).map(async name=>import('../builds/'+name+'/src-js/index.js')));
let seed=0x45e47d;
function pick(xs){ seed=(Math.imul(seed,1664525)+1013904223)>>>0; return xs[(seed>>>8)%xs.length]; }
let checks=0;
const chars=['A','x','\\','\r','\n','\0','\u2028','\u2029','‘','"',"'",'🦀','한','é','\\xFF','\\u{1F631}','\\uDC00','\\uD800','\\8','\\u0','\\\n','\\\r\n','\\x','\\xGG','\\a','\\t'];
const endings=['',';let x=0;','//eof','/*@license x*/','/**//**/','/**\n*/x','\r\n;"ok"','\n#'];
for(let i=0;i<8192;i++){
 const quote=i%2?"'":'"';
 const before=pick(['let a=','const s=','foo(', '{a:', '','x=>','<p id=', 'return ', '//@license\n', '/*\nπ*/']);
 const text=before+quote+'z'.repeat((i>>1)%129)+pick(chars)+pick(chars)+'z'.repeat((i>>2)%33)+pick(chars)+(i%5?quote:'')+pick(endings);
 for(const rawTransfer of [false,true]){
  const options={rawTransfer,range:!!(i&2),sourceType:'module',astType:(i&4)?'ts':'js'};
  const ref=a.parseSync('test.tsx',text,options);
  const out=i%31===0?await b.parse('test.tsx',text,options):b.parseSync('test.tsx',text,options);
  for(const key of ['program','module','errors','comments'])assert.deepStrictEqual(out[key],ref[key]);
  checks++;
 }
}
console.log({checks,seed});
