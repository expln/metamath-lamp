const G=require(require('path').join(__dirname,'snap_load.js'));
const edge=(u,name)=>{for(let k=G.eStart[u];k<G.eStart[u+1];k++) if(G.ename(k)===name) return G.eTo[k]; return -1};
const envOf=u=>edge(u,'**UNKNOWN SLOT 1**');
const vars=u=>{const r=[];for(let k=G.eStart[u];k<G.eStart[u+1];k++){const n=G.ename(k); if(!['shape','enclosing_environment','callee_slot','**UNKNOWN SLOT 2**'].includes(n)) r.push(n+':'+G.label(G.eTo[k]).replace('JSObject','').replace('JSString','str'))} return r.join(',')};
const groups=new Map(); let f1=-1;
for(let k=G.eStart[0];k<G.eStart[1];k++){ const n=G.ename(k); if(!n.startsWith('mCallback, holder')) continue;
  const f=G.eTo[k]; if(n.includes('38a5dd90')) f1=f; const s=edge(f,'JSFunction script'); const key=s;
  if(!groups.has(key)) groups.set(key,{n:0,ex:f,fns:[]}); const g=groups.get(key); g.n++; g.fns.push(f); }
const arr=[...groups.entries()].sort((a,b)=>b[1].n-a[1].n);
for(const [s,g] of arr.slice(0,8)){ const f=g.ex; let e=envOf(f), d=[]; for(let i=0;i<4&&e>=0;i++){ d.push('{'+vars(e)+'}'); e=edge(e,'enclosing_environment'); }
  console.log(g.n,'x script#'+s, (f1>=0&&g.fns.includes(f1))?'<== contains F1':'', '\n    env chain:', d.join(' <- ').slice(0,600)); }
console.log('F1 script', edge(f1,'JSFunction script'));
