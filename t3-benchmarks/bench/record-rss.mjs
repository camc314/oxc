// Imported by fresh-process trials. Report after all measured parsing is done.
import {appendFileSync} from 'node:fs';
process.once('exit',()=>{
 const usage=process.resourceUsage();
 appendFileSync(process.env.RSS_LOG,JSON.stringify({file:process.argv.at(-1),maxRSSKiB:usage.maxRSS,...process.memoryUsage()})+'\n');
});
