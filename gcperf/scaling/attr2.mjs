import fs from 'node:fs'; import {instantiate} from './julia.mjs';
const [,,trees,survive,secs]=process.argv.map(Number),idle=!!process.env.IDLE; const {instance}=await instantiate(fs.readFileSync('k2.wasm')); const {setup,op}=instance.exports;
const fd=process.platform==='linux'?fs.openSync(`/proc/self/task/${process.pid}/schedstat`):-1,b=Buffer.alloc(96); let R=0,W=0; const sched=()=>{if(fd<0)return;const n=fs.readSync(fd,b,0,96,0);let a=0,c=0,k=0;for(let i=0;i<n;i++){const x=b[i];if(x===32){if(++k===2)break}else if(k===0)a=a*10+x-48;else c=c*10+x-48}R=a;W=c};
setup(BigInt(trees),BigInt(survive)); for(let i=0;i<8000;i++)op();
const N=Math.max(1e6,secs*2e5),d=new Float64Array(N).fill(1),w=new Float64Array(N).fill(1),r=new Float64Array(N).fill(1);
const go=ms=>{let n=0;const t0=performance.now();let last=t0;sched();let r0=R,w0=W;while(last<t0+ms&&n<N){if(idle){const x=performance.now();while(performance.now()-x<.025);}else op();sched();const t=performance.now();d[n]=t-last;w[n]=(W-w0)/1e6;r[n++]=(R-r0)/1e6;last=t;r0=R;w0=W}return [n,(last-t0)/1e3]};
go(200);console.log('MEASURE');const [n,el]=go(secs*1e3),o=[...Array(n).keys()].sort((a,b)=>d[b]-d[a]).slice(0,3);let m=0,c=0;for(let i=0;i<n;i++){m=Math.max(m,d[i]-w[i]);c+=d[i]>1}
console.log(`ops/s ${Math.round(n/el)}  over1ms ${c}  max ${d[o[0]].toFixed(2)}  max without OS wait ${m.toFixed(2)}  slowest(total/run/oswait): ${o.map(i=>[d[i],r[i],w[i]].map(x=>x.toFixed(2)).join('/')).join('  ')}`);

fs.writeFileSync(process.env.DUMP,Buffer.concat([d.slice(0,n),d.slice(0,n).map((x,i)=>x-w[i])].map(x=>Buffer.from(x.buffer))));
