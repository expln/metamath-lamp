const G=require(require('path').join(__dirname,'snap_load.js'));
const e=(u,n)=>{ for(let k=G.eStart[u];k<G.eStart[u+1];k++) if(G.ename(k)===n) return G.eTo[k]; return -1};
const isEnv=u=>/LexicalEnvironment|\(Call\)/.test(G.label(u));
const nvars=u=>G.eStart[u+1]-G.eStart[u];
// walk scope chains: from functions -> env; env -> enclosing + captured vars (only functions/strings/plain objects one level)
const seen=new Set(), q=[22315], found=[];
while(q.length){ const u=q.pop(); if(seen.has(u)) continue; seen.add(u);
  const L=G.label(u);
  if(L==='JSString'){ if(G.size[u]>1e6) found.push(`string #${u} ${(G.size[u]/2**20)|0}MB`); continue }
  if(L==='JSObject(Function)'){ const env=e(u,'**UNKNOWN SLOT 1**'); if(env>=0) q.push(env); continue }
  if(isEnv(u)){ if(nvars(u)>20) continue; // module scope: stop
    for(let k=G.eStart[u];k<G.eStart[u+1];k++){ const n=G.ename(k), v=G.eTo[k]; if(n==='shape'||n.startsWith('**UNKNOWN SLOT 2')) continue; q.push(v);} continue }
  if(L==='JSObject(Object)'){ // a captured record: note interesting fields, follow fileText/ast one level
    for(const f of ['fileText','ast','preCtxData','ctxV','singleScopes']){ const v=e(u,f); if(v>=0){ found.push(`object #${u} has .${f} -> #${v}`); if(f==='fileText'||f==='ast') q.push(v); } }
    const z=e(u,'_0'); if(z>=0) q.push(z);
  }
}
console.log(found.join('\n'));
