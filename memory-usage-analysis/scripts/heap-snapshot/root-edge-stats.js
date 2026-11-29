const G=require(require('path').join(__dirname,'snap_load.js'));
const c={}; const samples={};
for(let k=G.eStart[0];k<G.eStart[1];k++){ const n=G.ename(k).replace(/0x[0-9a-f]+/,'#'); c[n]=(c[n]||0)+1; if(G.ename(k).includes('38a5dd90')) console.log('holder edge:',G.ename(k),'->',G.label(G.eTo[k])); }
console.log(Object.entries(c).sort((a,b)=>b[1]-a[1]).slice(0,30));
