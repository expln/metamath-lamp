const G=require(require('path').join(__dirname,'snap_load.js')); const fs=require('fs');
const N=G.N,E=G.eTo.length; const b=fs.readFileSync('rev.bin');
const rc=new Int32Array(b.buffer,b.byteOffset,N+1), rs=new Int32Array(b.buffer,b.byteOffset+4*(N+1),E), rk=new Int32Array(b.buffer,b.byteOffset+4*(N+1)+4*E,E);
function up(v,depth,max,prefix,printed){ if(depth>max) return;
  for(let p=rc[v];p<rc[v+1];p++){ const u=rs[p]; const line=`${prefix}<-[${G.ename(rk[p])}]- ${G.label(u)}#${u}`;
    if(printed.has(u)){ console.log(line+' (seen)'); continue } printed.add(u); console.log(line); if(u!==0) up(u,depth+1,max,prefix+'  ',printed); } }
for(const t of process.argv.slice(3).map(Number)){ console.log('\n=== retainers of',G.label(t),'#'+t); up(t,0,+process.argv[2],'  ',new Set()); }
