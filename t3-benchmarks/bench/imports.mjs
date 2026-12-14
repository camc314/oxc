// Full parse and metadata materialization on progressively larger valid modules.
import {strict as assert} from 'node:assert';
const names=process.argv.slice(2);
const parsers=await Promise.all(names.map(async name=>({name,parse:(await import('../builds/'+name+'/src-js/index.js')).parseSync})));
const generate=n=>Array.from({length:n},(_,i)=>`import {x as x${i}, y as y${i}} from "m${i%17}";`).join('\n');
for(const n of [16,128,512,1024]){
 const text=generate(n);
 for(const rawTransfer of [true,false]){
  const options={rawTransfer};
  const times=Math.max(1,Math.round(4096/n));
  function pass(parse){
   const {program,module,errors}=parse('x.js',text,options);
   if(errors.length||program.body.length!==n||module.staticImports.length!==n||module.staticImports.at(-1).entries[1].localName.value!=='y'+(n-1))throw Error('unexpected parse');
   return module;
  }
  const reference=pass(parsers[0].parse);
  for(const {parse} of parsers){assert.deepEqual(pass(parse),reference);pass(parse);}
  for(let i=-1;i<10;i++){
   for(const {name,parse} of parsers){
    global.gc();
    const start=performance.now();
    for(let j=0;j<times;j++)pass(parse);
    if(i>=0)console.log(name,rawTransfer?'raw':'json',n,i,(performance.now()-start)/times);
   }
   parsers.reverse();
  }
 }
}
