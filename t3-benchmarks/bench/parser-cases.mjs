import assert from 'node:assert/strict';
const [test,...versions]=process.argv.slice(2);
const parsers=await Promise.all(versions.map(async name=>{
 const {parseSync,parse}=await import('../builds/'+name+'/src-js/index.js');
 const {parseSyncRawImpl,returnBufferToCache}=await import('../builds/'+name+'/src-js/raw-transfer/common.js');
 return {name,parseSync,parse,parseSyncRawImpl,returnBufferToCache};
}));
const options={lang:'js',sourceType:'module'};
const probes=[];
const trials=[];
if(test==='lists'){
 for(const n of [0,1,2,3,4,5,6,8,10,15,16,17,18,31,32,33,64,129]){
  const xs=Array.from({length:n},(_,i)=>'x'+i);
  const args=xs.join(',');
  for(const source of [
   'function fn('+args+'){f('+args+');}', 'const a = { '+args+' };',
   'let b=['+args+'];','{'+xs.map(x=>'let '+x+';').join('')+'}',
   'const [ '+args+' ]=items;', 'const arr=['+args+',...tail];',
   'const a=fn('+args+', ...);','const a = ['+args+', ...xs];',
   'class C {'+xs.map(x=>x+'=1;').join('')+'}',
   'import {'+args+'} from "x";export {'+args+'};'
  ]) probes.push(source);
  if([4,5,8,16,17,32,129].includes(n)) {
   trials.push(['call',n,('fn('+args+');').repeat(256)]);
   trials.push(['block',n,('{'+xs.map(x=>x+';').join('')+'}').repeat(256)]);
  }
 }
}else if(test==='indentation'){
 for(const n of [0,1,2,4,6,7,8,9,12,16,24,32,64,128]){
  const indent=' '.repeat(n);
  trials.push(['spaces',n,('a;\n'+indent).repeat(1024)]);
  if([2,8,16,64].includes(n))trials.push(['crlf',n,('a;\r\n'+indent).repeat(1024)]);
  probes.push('a;\n'+indent+'b;');
 }
 trials.push(['tab',1,'a;\n\t'.repeat(1024)]);
 trials.push(['mixed',1024,Array.from({length:1024},(_,i)=>'a;\n'+' '.repeat((Math.floor(i/16)%7)*2)).join('')]);
}else if(test==='identifiers'){
 for(const n of [1,2,3,4,6,8,12,15,16,17,24,32,64,128,256,4095]){
  const id='aZ$_09'.repeat(Math.ceil(n/6)).slice(0,n);
  const count=Math.min(1024,Math.floor(131072/n));
  trials.push(['plain',n,'['+(id+',').repeat(count)+'];']);
  if([1,8,16,32,256].includes(n))trials.push(['unicode',n,'['+(id+'π,').repeat(count)+'];']);
  probes.push('let '+id+'=1;'+id+'π');
 }
 const types=['i','nextItem','getStringValue','count','f','$scope','Longer_Identifier_12','小','𐐀','$0','a.b','foo'];
 trials.push(['mixed',1024,'['+Array.from({length:1024},(_,i)=>types[i%types.length]).join(',')+'];']);
}else if(test==='strings'){
 for(const n of [0,1,2,7,14,15,16,17,18,31,32,33,63,64,65,255,256,4095]){
  for(const q of ["'",'"']){
   const p='x'.repeat(n);
   for(const end of [q,'🦀'+q,'\r'+q,'\n'+q,'\\'+q+'x'+q,'','\0'+q,'\\uD800'+q,'\\x41'+q,'\\xZZ'+q,'\u2028'+q,'\\\r\nxxy'+q,'\\'+q+'🦀','\\'])probes.push('const s='+q+p+end);
  }
  if([1,7,15,16,17,32,64,256,4095].includes(n)){
   const text='x'.repeat(n);
   const count=Math.min(512,Math.floor(131072/n));
   trials.push(['plain',n,'['+('"'+text+'",').repeat(count)+'];']);
   trials.push(['escaped',n,'['+("'"+text+"\\n',").repeat(count)+'];']);
  }
 }
}else throw Error('unknown trial');
let cases=0;
for(const text of probes)for(const rawTransfer of [true,false]){
 const o={...options,rawTransfer,range:true};
 const ref=parsers[0].parseSync('x.js',text,o);
 for(const p of parsers.slice(1))for(const actual of [p.parseSync('x.js',text,o),await p.parse('x.js',text,o)]){
  for(const k of ['program','module','comments','errors'])assert.deepStrictEqual(actual[k],ref[k]);
  cases++;
 }
}
console.error('checked',cases);
for(const [mode,n,text] of trials){
 const loops=Math.max(3,Math.min(32,Math.ceil(120000/text.length)));
 for(const p of parsers)assert.equal(p.parseSync('x.js',text,options).errors.length,0);
 for(let i=-2;i<16;i++){
  for(const p of parsers){
   global.gc();
   const start=performance.now();
   for(let j=0;j<loops;j++)p.parseSyncRawImpl('x.js',text,options,p.returnBufferToCache);
   if(i>=0)console.log(p.name,mode,n,i,(performance.now()-start)/loops);
  }
  parsers.reverse();
 }
}
