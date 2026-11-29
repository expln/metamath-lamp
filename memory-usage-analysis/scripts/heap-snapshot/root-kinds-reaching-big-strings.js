const G=require(require('path').join(__dirname,'snap_load.js')); G.bfs();
const N=G.N, E=G.eTo.length;
// reverse adjacency
const rc=new Int32Array(N+1); for(let k=0;k<E;k++){const v=G.eTo[k]; if(v>=0) rc[v+1]++} for(let i=0;i<N;i++) rc[i+1]+=rc[i];
const rs=new Int32Array(E), fill=rc.slice(0,N), src=new Int32Array(E);
for(let u=0;u<N;u++) for(let k=G.eStart[u];k<G.eStart[u+1];k++){const v=G.eTo[k]; if(v>=0){const p=fill[v]++; rs[p]=u; src[p]=k}}
const big=[]; for(let i=0;i<N;i++) if(G.size[i]>1e9) big.push(i);
for(const t of big){
  const anc=new Uint8Array(N); const q=[t]; anc[t]=1;
  while(q.length){const v=q.pop(); for(let p=rc[v];p<rc[v+1];p++){const u=rs[p]; if(!anc[u]){anc[u]=1; if(u!==0) q.push(u)}}}
  const groups={}; for(let k=G.eStart[0];k<G.eStart[1];k++){ const v=G.eTo[k]; if(v>=0&&anc[v]){ const n=G.ename(k).replace(/0x[0-9a-f]+/,'#'); groups[n]=(groups[n]||0)+1 } }
  console.log('\nstring via',G.ename(G.pe[t]),'— root edges that reach it:',groups);
  global['anc_'+G.ename(G.pe[t])]=anc;
}
// For the old string (via 'i'), list distinct DOM-wrapper root holders reaching it, with element types
const anc=global['anc_i'];
const els={}; for(let k=G.eStart[0];k<G.eStart[1];k++){const v=G.eTo[k]; if(v>=0&&anc[v]&&G.ename(k).startsWith('Preserved')) {const l=G.label(v); els[l]=(els[l]||0)+1}}
console.log('DOM elements reaching old string:',els);
const cbs=[]; for(let k=G.eStart[0];k<G.eStart[1];k++){const v=G.eTo[k]; if(v>=0&&anc[v]&&G.ename(k).startsWith('mCallback,')) cbs.push(G.ename(k))}
console.log('mCallback holders reaching old string:',cbs.length, cbs.slice(0,5));
