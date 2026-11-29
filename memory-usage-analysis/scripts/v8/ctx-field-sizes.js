const R=require('path').join(__dirname,'../../../src/metamath/');
const fs=require('fs');
const P=require(R+'mm-utils/MM_parser.res.js'); const C=require(R+'mm-utils/MM_context.res.js');
const H=require(require('path').join(__dirname,'../../../node_modules/@rescript/runtime/lib/js/Belt_HashMapString.js'));
const g=()=>{for(let i=0;i<5;i++)global.gc();return process.memoryUsage().heapUsed/1e6|0};
const k=process.argv[2];
function build(){ let text=fs.readFileSync((process.env.SET_MM||'set.mm'),'utf8'); return C.loadContext(P.parseMmFile(text)[0]); }
let data;
(function(){ const ctx=build(); const arr=[]; if(k==='ALL'){data=structuredClone(ctx);return}
  H.forEach(ctx.contents.frames,(l,f)=>arr.push(k==='frameNo'?Object.fromEntries(Object.entries(f).filter(([a])=>!['descr','descrNorm','proof','hyps','disj'].includes(a))):f[k])); data=structuredClone(arr); })();
const base=3; console.log(k, g()-base);
