import {readFileSync} from 'node:fs';
import assert from 'node:assert/strict';
import {loadFile} from './bench/corpus.mjs';
import {parseSync} from '../builds/tokenmain/src-js/index.js';
let bulk=0,bulkBytes=0;
let directives=0,statements=0,files=0,all=0,one=0,strings=0,plain=0,long=0,chars=0,longChars=0,max=0;
const exportsByKind={};
for(const path of JSON.parse(readFileSync('results/files.json'))){
 const {lang,sourceType,text}=loadFile(path);
 const r=parseSync(path,text,{lang,sourceType,rawTransfer:true,experimentalTokens:true});
 assert.equal(r.errors.length,0);
 files++;statements+=r.program.body.length;
 for(const stmt of r.program.body)if(typeof stmt.directive==='string')directives++;
 const kinds=new Set();
 let entries=0;
 for(const exp of r.module.staticExports){
  for(const e of exp.entries){
   kinds.add(e.moduleRequest==null?'local':e.importName.kind==='AllButDefault'?'star':'indirect');
   entries++;
  }
 }
 const name=kinds.size===0?'none':kinds.size>1?'mixed':Array.from(kinds)[0];
 const counts=exportsByKind[name]??={files:0,entries:0,groups:0};
 counts.files++;counts.entries+=entries;counts.groups+=r.module.staticExports.length;
 for(const token of r.tokens){
  all++;if(token.end===token.start+1)one++;
  if(token.type!=='String')continue;
  strings++;
  const value=token.value;
  if(value.includes('\\')||!(value.startsWith('"')||value.startsWith("'")))continue;
  plain++;const n=Buffer.byteLength(value)-2;
  chars+=n;max=Math.max(max,n);
  if(n>=64){bulk++;bulkBytes+=n-64;}
  if(n>=16){long++;longChars+=n;}
 }
}
assert.equal(all,15285009);
console.log(JSON.stringify({files,statements,directives,all,one,strings,plain,long,chars,longChars,max,bulk,bulkBytes,exportsByKind},null,2));
