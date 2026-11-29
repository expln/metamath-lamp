const G=require(require('path').join(__dirname,'snap_load.js'));
const N=G.N; const par=new Int32Array(N), pe=new Int32Array(N), q=new Int32Array(N);
const targets=process.argv.slice(2).map(Number);
const excluded=new Set();
function bfs(t){ par.fill(-1); let h=0,tl=0; q[tl++]=0; par[0]=0;
  while(h<tl){const u=q[h++]; if(u===t) break; for(let k=G.eStart[u];k<G.eStart[u+1];k++){ if(excluded.has(k)) continue; const v=G.eTo[k]; if(v>=0&&par[v]<0){par[v]=u;pe[v]=k;q[tl++]=v}}}
  if(par[t]<0) return null; const path=[]; for(let i=t;i!==0;i=par[i]) path.push(pe[i]); return path.reverse(); }
for(const t of targets){ excluded.clear(); console.log('\n######## target',G.label(t),'#'+t);
  for(let it=0; it<12; it++){ const path=bfs(t); if(!path){console.log('  -> no more paths'); break}
    const s=path.map(k=>`[${G.ename(k).replace(/, holder 0x[0-9a-f]+/,'')}]`+G.label(G.eTo[k]).replace('JSObject','')).join(' ');
    console.log(`  path ${it+1} (len ${path.length}): ${s.slice(0,600)}`);
    excluded.add(path[0]); // cut at the root edge
  } }
