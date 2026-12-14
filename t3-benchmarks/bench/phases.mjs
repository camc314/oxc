import {loadFile} from './bench/corpus.mjs';
import {readFileSync} from 'node:fs';
const name=process.argv[2];
const {parseSync}=await import('../builds/'+name+'/src-js/bindings.js');
const {jsonParseAst}=await import('../builds/'+name+'/src-js/wrap.js');
const files=JSON.parse(readFileSync('results/files.json')).map(loadFile);
const t=()=>performance.now();
const groups=Array.from({length:3},()=>({files:0,bytes:0,parse:0,metadata:0,transfer:0,decode:0,statements:0}));
let count=0;
function run({text,path,lang,sourceType},row){
 const a=t(),res=parseSync(path,text,{lang,sourceType}),b=t();
 const {module,comments,errors}=res,c=t();
 const json=res.program,d=t();
 const ast=jsonParseAst(json),e=t();
 if(errors.length)throw Error(path);
 if(!row)return;
 const g=groups[/[^\x00-\xff]/.test(json)?2:/[^\x00-\x7f]/.test(json)?1:0];
 g.files++;g.bytes+=json.length;g.parse+=b-a;g.metadata+=c-b;g.transfer+=d-c;g.decode+=e-d;g.statements+=ast.body.length;count+=ast.body.length;
}
for(let i=0;i<128;i++)run(files[Math.floor(i*files.length/128)],false);
global.gc();
for(const f of files)run(f,true);
console.log(name,count,JSON.stringify(groups));
