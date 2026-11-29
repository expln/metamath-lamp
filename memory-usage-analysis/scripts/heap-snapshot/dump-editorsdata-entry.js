const G=require(require('path').join(__dirname,'snap_load.js'));
const e=(u,n)=>{ if(u<0)return -1; for(let k=G.eStart[u];k<G.eStart[u+1];k++) if(G.ename(k)===n) return G.eTo[k]; return -1};
const props=u=>{const r=[];for(let k=G.eStart[u];k<G.eStart[u+1];k++) r.push(G.ename(k)+'→'+G.label(G.eTo[k]).replace('JSObject','')+'#'+G.eTo[k]);return r};
console.log('entry #9587583:', props(9587583).join('\n   '));
const buckets=4128154; console.log('\nbuckets array:', props(buckets).join(' | '));
const st=e(9587583,'state'); console.log('\nentry.state.preCtxData#', e(st,'preCtxData'));
