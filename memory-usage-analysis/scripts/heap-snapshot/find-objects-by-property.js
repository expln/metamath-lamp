const G=require(require('path').join(__dirname,'snap_load.js')); G.bfs();
const want=new Map(['singleScopes','ctxV','byLabel','srcs','fileText','frames','allLabels'].map(w=>[w,new Set()]));
for(let u=0;u<G.N;u++) for(let k=G.eStart[u];k<G.eStart[u+1];k++){ const s=want.get(G.ename(k)); if(s) s.add(u); }
for(const [w,us] of want){ console.log('\n#### objects with property',w,':',us.size);
  for(const u of [...us].slice(0,10)) { const p=G.path(u).split('\n').map(s=>s.trim()); console.log('  - depth',p.length,': '+p.slice(1,5).join(' ')+' ... '+p.slice(-4).join(' ')); }
}
