import {readFileSync} from "node:fs";
import assert from "node:assert/strict";
import {loadFile} from "./bench/corpus.mjs";
const [a,b]=await Promise.all(process.argv.slice(2).map(async v=>(await import('../builds/'+v+'/src-js/bindings.js')).parseSync));
const paths=JSON.parse(readFileSync('results/files.json'));
for (const range of [false,true]){
 let size=0;
 for(const path of paths){
  const {text,lang,sourceType}=loadFile(path),options={lang,sourceType,range};
  const ref=a(path,text,options), next=b(path,text,options);
  const r=ref.program,n=next.program;
  assert.ok(r===n,path);
  assert.equal(ref.errors.length+next.errors.length,0);
  assert.deepEqual(ref.module,next.module);
  assert.deepEqual(ref.comments,next.comments);
  size+=Buffer.byteLength(n);
 }
 console.log({range,count:paths.length,size});
}
