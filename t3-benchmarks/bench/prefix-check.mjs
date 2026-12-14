import assert from 'node:assert/strict';
import {readFileSync} from 'node:fs';
import {loadFile} from './bench/corpus.mjs';
const [control,candidate]=await Promise.all(process.argv.slice(2).map(name=>import('../builds/'+name+'/src-js/index.js')));
let checks=0;
for(const depth of [0,1,2,3,4,5,6,7,8,9,16,31,32,127,4095,65536]){
 for(const char of ['é','🦀','漢','\ud800','\uFEFF','\0','\x7f']){
  for(const pad of ['',' ','  ','   ']){
   const text=' '.repeat(depth)+'"'+char+'";const ascii="plain";let café="🌅";'+pad;
   for(const astType of ['ts','js']){
    const o={rawTransfer:true,astType,range:true,experimentalParent:true};
    const ref=control.parseSync('t.ts',text,o);
    for(const r of [candidate.parseSync('t.ts',text,o),await candidate.parse('t.ts',text,o)]){
      assert.deepStrictEqual(r,ref);
      checks++;
    }
   }
  }
 }
}
for(const prefix of ['','//','/*','"','const a = "x"; //','let x = \n']){
 for(const tail of ['é','共','🌌','⏱ ','\udfff','\x01','\0','']){
  for(const n of [0,1,2,3,4,5,6,7]){
   const text=prefix+' '.repeat(n)+tail;
   const options={rawTransfer:true,range:true};
   const ref=control.parseSync('e.js',text,options);
   assert.deepStrictEqual(candidate.parseSync('e.js',text,options),ref);
   checks++;
  }
 }
}
let nonAscii=0,bytes=0,scanned=0,late=0,tailBytes=0;
for(const path of JSON.parse(readFileSync('results/files.json'))){
 const {text}=loadFile(path);
 const i=text.search(/[^\x00-\x7f]/);
 bytes+=Buffer.byteLength(text);
 if(i===-1)continue;
 nonAscii++;scanned+=i;
 if(i>=4096){late++;tailBytes+=i;}
}
console.log({checks,nonAscii,bytes,scanned,late,tailBytes});
