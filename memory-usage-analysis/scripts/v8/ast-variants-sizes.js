const R=require('path').join(__dirname,'../../../src/metamath/');
const fs=require('fs');
const P=require(R+'mm-utils/MM_parser.res.js'); const C=require(R+'mm-utils/MM_context.res.js');
const H=require(require('path').join(__dirname,'../../../node_modules/@rescript/runtime/lib/js/Belt_HashMapString.js'));
const g=()=>{for(let i=0;i<5;i++)global.gc();return process.memoryUsage().heapUsed/1e6|0};
const strip=process.argv[2]||'';
let text=fs.readFileSync((process.env.SET_MM||'set.mm'),'utf8');
let ast=P.parseMmFile(text)[0];
if (strip==='ast') { const c=structuredClone(ast); text=null; ast=null; console.log('ast clone only', g()); process.exit(); }
if (strip==='astNoComments') { (function w(n){ if(n.stmt.TAG==='Block'){n.stmt.statements=n.stmt.statements.filter(s=>s.stmt.TAG!=='Comment'); n.stmt.statements.forEach(w)}})(ast);
  const c=structuredClone(ast); text=null; ast=null; console.log('ast clone w/o comments', g()); process.exit(); }
if (strip==='astNoProofs') { (function w(n){ if(n.stmt.TAG==='Block')n.stmt.statements.forEach(w); if(n.stmt.TAG==='Provable')n.stmt.proof=undefined})(ast);
  const c=structuredClone(ast); text=null; ast=null; console.log('ast clone w/o proofs', g()); process.exit(); }
let ctx=C.loadContext(ast); ast=null; text=null;
for (const k of strip.split(',').filter(x=>x)) H.forEach(ctx.contents.frames,(l,f)=>{f[k]=undefined});
let c=structuredClone(ctx); ctx=null;
console.log('ctx clone, stripped=['+strip+']', g());
