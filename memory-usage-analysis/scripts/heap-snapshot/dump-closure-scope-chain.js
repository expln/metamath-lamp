const G=require(require('path').join(__dirname,'snap_load.js'));
const e=(u,n)=>{ if(u<0)return -1; for(let k=G.eStart[u];k<G.eStart[u+1];k++) if(G.ename(k)===n) return G.eTo[k]; return -1};
const props=u=>{const r=[];for(let k=G.eStart[u];k<G.eStart[u+1];k++){const n=G.ename(k); if(n!=='shape') r.push(n+'→'+G.label(G.eTo[k]).replace('JSObject','')+'#'+G.eTo[k])} return r.join(', ')};
const F1=22315; console.log('F1:',props(F1));
let env=e(F1,'**UNKNOWN SLOT 1**');
for(let i=0;i<9&&env>=0;i++){ console.log('\nenv',i,G.label(env),':',props(env).slice(0,400));
  for(let k=G.eStart[env];k<G.eStart[env+1];k++){const n=G.ename(k), v=G.eTo[k]; if(/^[a-zA-Z_$]{1,3}$/.test(n) && G.label(v)==='JSObject(Object)') console.log('    ',n,'= {',props(v).slice(0,300),'}');}
  env=e(env,'enclosing_environment'); }
