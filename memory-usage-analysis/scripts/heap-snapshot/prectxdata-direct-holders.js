const G=require(require('path').join(__dirname,'snap_load.js')); const fs=require('fs');
const N=G.N,E=G.eTo.length; const b=fs.readFileSync('rev.bin');
const rc=new Int32Array(b.buffer,b.byteOffset,N+1), rs=new Int32Array(b.buffer,b.byteOffset+4*(N+1),E), rk=new Int32Array(b.buffer,b.byteOffset+4*(N+1)+4*E,E);
const e=(u,n)=>{ if(u<0)return -1; for(let k=G.eStart[u];k<G.eStart[u+1];k++) if(G.ename(k)===n) return G.eTo[k]; return -1};
const P={91609:'OLD',4032707:'NEW',801535:'EMPTY'};
// holders: objects with field preCtxData/ne etc pointing to P; report holder's own retainer edge names (one level up)
for(const t of Object.keys(P).map(Number)){ const out={};
  for(let p=rc[t];p<rc[t+1];p++){ const u=rs[p]; const en=G.ename(rk[p]); const ups=[]; for(let q=rc[u];q<rc[u+1];q++) ups.push(G.ename(rk[q])); const key=`${G.label(u)}.${en}  <- [${[...new Set(ups)].slice(0,6).join(',')}]`; out[key]=(out[key]||0)+1; }
  console.log('\n'+P[t]+' preCtxData #'+t+' direct holders:'); for(const [k,v] of Object.entries(out)) console.log('  ',v,'x',k.slice(0,190)); }
