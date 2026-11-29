const G=require(require('path').join(__dirname,'snap_load.js')); G.bfs();
const N=G.N, E=G.eTo.length;
const rc=new Int32Array(N+1); for(let k=0;k<E;k++){const v=G.eTo[k]; if(v>=0) rc[v+1]++} for(let i=0;i<N;i++) rc[i+1]+=rc[i];
const rs=new Int32Array(E), rk=new Int32Array(E), fill=rc.slice(0,N);
for(let u=0;u<N;u++) for(let k=G.eStart[u];k<G.eStart[u+1];k++){const v=G.eTo[k]; if(v>=0){const p=fill[v]++; rs[p]=u; rk[p]=k}}
require('fs').writeFileSync('rev.bin',Buffer.concat([Buffer.from(rc.buffer),Buffer.from(rs.buffer),Buffer.from(rk.buffer)]));
const big=[]; for(let i=0;i<N;i++) if(G.size[i]>1e9) big.push(i);
const target=+process.argv[2]||0;
const t=big.find(i=>G.ename(G.pe[i])===(process.argv[3]||'i'));
// reverse tree print, depth-limited, each node printed once
const printed=new Set();
function up(v,depth,prefix){ if(depth>+(process.argv[4]||14)) return; 
  for(let p=rc[v];p<rc[v+1];p++){ const u=rs[p]; const line=`${prefix}<-[${G.ename(rk[p])}]- ${G.label(u)}#${u}`; 
    if(printed.has(u)){ console.log(line+' (seen)'); continue } printed.add(u); console.log(line); if(u!==0) up(u,depth+1,prefix+'  '); } }
console.log(G.label(t),'#'+t); up(t,0,'  ');
