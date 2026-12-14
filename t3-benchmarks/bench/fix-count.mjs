import {readFileSync} from 'node:fs';
import {loadFile} from './bench/corpus.mjs';
import {parseSync} from '../builds/head/src-js/bindings.js';
let files=0,noFixes=0,bytes=0,noFixBytes=0,bigints=0,regexes=0,radix=0,radixFiles=0;
for(const p of JSON.parse(readFileSync('results/files.json'))){
 const {path,text,lang,sourceType}=loadFile(p);
 const {program,errors,module,comments}=parseSync(path,text,{lang,sourceType});
 if(errors.length)throw Error(path);
 const n=Buffer.byteLength(program);
 files++;bytes+=n;
 if(program.endsWith('\n,"fixes":[]}')){noFixes++;noFixBytes+=n;}
 else {
  const {node,fixes}=JSON.parse(program);
  const oldRadix=radix;
  for(const keys of fixes){
   const lit=keys.reduce((obj,k)=>obj[k],node);
   if(lit.bigint!==undefined){
    bigints++;
    if(/^0[box]/i.test(lit.raw))radix++;
   }else if(lit.regex)regexes++;
   else throw Error(path);
  }
  if(oldRadix!==radix)radixFiles++;
 }
}
console.log({files,noFixes,bytes,noFixBytes,bigints,regexes,radix,radixFiles});
