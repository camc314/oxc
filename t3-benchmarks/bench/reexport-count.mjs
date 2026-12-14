import {loadFile} from './bench/corpus.mjs';
import {readFileSync} from 'node:fs';
import {parseSync} from '../builds/head/src-js/index.js';
let upper=0,imp=0,exp=0,files=0,both=0;
for (const p of JSON.parse(readFileSync('results/files.json'))){
 const {path,text,sourceType,lang}=loadFile(p);
 const {staticImports,staticExports}=parseSync(path,text,{rawTransfer:true,sourceType,lang}).module;
 const count=list=>list.reduce((n,d)=>n+d.entries.length,0);
 let n=count(staticImports),m=count(staticExports);
 files++; if(n>=32)imp++;if(m>=32)exp++;
 if(n>=32&&m>=32){both++;upper+=n*m;}
}
console.log({files,imp,exp,both,upper});
