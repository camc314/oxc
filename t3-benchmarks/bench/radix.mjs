import assert from 'node:assert/strict';
const parsers = await Promise.all(process.argv.slice(2).map(async name=>{
 const {parseSync,parse}=await import('../builds/'+name+'/src-js/index.js');
 const {parseSyncRawImpl,returnBufferToCache}=await import('../builds/'+name+'/src-js/raw-transfer/common.js');
 return {name,parseSync,parse,parseSyncRawImpl,returnBufferToCache};
}));
const options={sourceType:"module",lang:"js",range:true};
let count=0;
for(const [prefix,base] of [['0x',16],['0X',16],['0o',8],['0O',8],['0b',2],['0B',2],['',10]]){
 const inputs=[];
 for(const bits of [1,3,7,16,31,32,53,63,64,65,90,125,126,127,128,129,130,255,512,1024]){
  for(const delta of [-1n,0n,1n]){
   const value=(1n<<BigInt(bits))+delta;
   const digits=value.toString(base);
   for(const body of [digits,digits.toUpperCase().replace(/(.{4})(?=.)/g,'$1_'),...(prefix?['0'.repeat(132)+digits]:[])]){
    inputs.push([prefix+body+'n',value]);
   }
  }
 }
 const text='/*π🦀*/ ['+inputs.map(e=>e[0]).join(',')+']';
 for(const rawTransfer of [true,false]){
  const opts={...options,rawTransfer};
  const ref=parsers[0].parseSync("radix.js",text,opts);
  assert.equal(ref.errors.length,0);
  const elements=ref.program.body[0].expression.elements;
  for(let i=0;i<elements.length;i++){
   assert.equal(elements[i].value,inputs[i][1]);
   assert.equal(elements[i].bigint,inputs[i][1].toString());
   assert.equal(elements[i].raw,inputs[i][0]);
  }
  for(const p of parsers.slice(1)){
   for(const actual of [p.parseSync("radix.js",text,opts),await p.parse("radix.js",text,opts)]){
    assert.deepEqual(actual.program,ref.program);
    assert.deepEqual(actual.errors,ref.errors);
    count+=elements.length;
   }
  }
 }
}
console.error('BigInt literals verified:',count);
for(const [name,radix,bits,separator] of [
 ['hex',16,64,false],['octal',8,48,false],['binary',2,32,false],
 ['separated',16,64,true],['boundary',16,128,false],['overflow',16,129,false],
 ['large',16,768,false],['decimal',10,64,false]]){
 const n=512;
 const arr=Array.from({length:n},(_,i)=>{
  const v=(1n<<BigInt(bits))-1n-BigInt(i*1739);
  const body=v.toString(radix);
  return ({16:'0x',2:'0b',8:'0o',10:''})[radix]+(separator?body.replace(/(.{4})(?=.)/g,'$1_'):body)+'n';
 });
 const text='const numbers = ['+arr.join(',')+'];';
 const loops=bits>256?8:32;
 for(const p of parsers)assert.equal(p.parseSync('x.js',text,options).program.body.length,1);
 for(let i=-2;i<16;i++){
  for(const p of parsers){
   global.gc();
   const start=performance.now();
   for(let k=0;k<loops;k++)p.parseSyncRawImpl('x.js',text,options,p.returnBufferToCache);
   if(i>=0)console.log(p.name,name,n,i,(performance.now()-start)/loops);
  }
  parsers.reverse();
 }
}
