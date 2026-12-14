import assert from 'node:assert/strict';
import { parse, parseSync } from './builds/timer/src-js/index.js';
const schedule=globalThis.setTimeout;
const cancel=globalThis.clearTimeout;
let timers=[],refreshes=0,cancels=0;
globalThis.setTimeout=(fn,delay,...args)=>{
 if(fn.name!=='clearBuffersCache')return schedule(fn,delay,...args);
 assert.equal(delay,10000);
 const t={fn,unref(){return t},refresh(){assert.equal(timers.at(-1),this);refreshes++;return this}};
 timers.push(t);
 return t;
};
globalThis.clearTimeout=t=>{
 if(!timers.includes(t))return cancel(t);
 cancels++;
};
const options={rawTransfer:true};
for(let i=0;i<1000;i++)assert.equal(parseSync('x.js','a();',options).program.body.length,1);
assert.deepEqual([timers.length,refreshes,cancels],[1,999,0]);
timers[0].fn();
assert.equal(parseSync('x.js','π++;',options).program.body.length,1);
assert.equal(timers.length,2);
await Promise.all(Array.from({length:16},async (_,i)=>{
 const r=await parse('x.js','let x='+i,options);
 assert.equal(r.program.body[0].declarations[0].init.value,i);
}));
assert.ok(cancels>0);
timers.at(-1).fn();
console.log({refreshes,cancels,timers:timers.length});
