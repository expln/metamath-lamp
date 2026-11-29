const G=require(require('path').join(__dirname,'snap_load.js'));
const e=(u,n)=>{ if(u<0)return -1; for(let k=G.eStart[u];k<G.eStart[u+1];k++) if(G.ename(k)===n) return G.eTo[k]; return -1};
for(const b of [8673911,8673912]){ let x=b; while(x>=0){ const v=e(x,'value'); console.log('bucket node#'+x,'key#'+e(x,'key'),'value#'+v,'preCtxData#'+e(v,'preCtxData'),'state#'+e(v,'state'),'state.preCtxData#'+e(e(v,'state'),'preCtxData'),'setState#'+e(v,'setState')); x=e(x,'next'); } }
