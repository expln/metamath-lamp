const R=require('path').join(__dirname,'../../../src/metamath/');
const fs=require('fs');const P=require(R+'mm-utils/MM_parser.res.js'); const C=require(R+'mm-utils/MM_context.res.js');
const H=require(require('path').join(__dirname,'../../../node_modules/@rescript/runtime/lib/js/Belt_HashMapString.js'));
const g=()=>{for(let i=0;i<5;i++)global.gc();return process.memoryUsage().heapUsed/1e6|0};
const intern=process.argv[2]==='intern';
let ctx=(function(){const c=C.loadContext(P.parseMmFile(fs.readFileSync((process.env.SET_MM||'set.mm'),'utf8'))[0]);
 if(intern){const m=new Map(); H.forEach(c.contents.frames,(l,f)=>{f.hyps=f.hyps.map(h=>{const k=h.typ+'|'+h.label+'|'+h.expr.join(',');let x=m.get(k);if(!x){m.set(k,h);x=h}return x})})}
 return structuredClone(c)})();
console.log(intern?'interned':'baseline','ctx clone', g()-3);
