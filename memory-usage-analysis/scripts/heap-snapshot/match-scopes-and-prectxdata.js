const G=require(require('path').join(__dirname,'snap_load.js'));
const e=(u,n)=>{ if(u<0)return -1; for(let k=G.eStart[u];k<G.eStart[u+1];k++) if(G.ename(k)===n) return G.eTo[k]; return -1};
const p=(u,...ns)=>ns.reduce((a,n)=>e(a,n),u);
const props=u=>{const r=[];for(let k=G.eStart[u];k<G.eStart[u+1];k++) r.push(G.ename(k)+'→'+G.label(G.eTo[k]).replace('JSObject',''));return r.join(', ')};
for(const ms of [797556, 9587305]){ const ss=p(ms,'singleScopes','objectElements[0]');
  console.log('mmScope#'+ms, 'props:', props(ms).slice(0,200));
  console.log('   ss0#'+ss,'ast._0#'+p(ss,'ast','_0'),'fileText._0#'+p(ss,'fileText','_0'),'allLabels#'+e(ss,'allLabels'), 'n singleScopes:', (()=>{const a=e(ms,'singleScopes');let c=0;for(let k=G.eStart[a];k<G.eStart[a+1];k++) if(G.ename(k).startsWith('objectElements'))c++;return c})()); }
// preCtxData objects: those with ctxV
const pcd=[]; for(let u=0;u<G.N;u++) if(e(u,'ctxV')>=0 && e(u,'frms')>=0) pcd.push(u);
for(const u of pcd){ const s0=p(u,'srcs','objectElements[0]');
  console.log('preCtxData#'+u,'srcs[0].ast#'+p(s0,'ast'),'ctxV.val.full#'+p(u,'ctxV','val','full'),'frms#'+e(u,'frms'),'allLabels#'+e(s0,'allLabels')); }
// the ss captured by the parse closure (path from mCallback): find object 'e' in env chain with fileText
