const {readAll,messages}=require(require('path').join(__dirname,'snap_common.js'));
const buf=readAll(process.argv[2]); console.log('bytes',buf.length);
let nodes=0, edges=0, stacks=0, first=true;
for (const [s,e] of messages(buf)) {
  if(first){first=false;continue}
  nodes++; let p=s;
  while(p<e){ let t=0,mul=1,b; do{b=buf[p++]; t+=(b&0x7f)*mul; mul*=128;}while(b&0x80);
    const f=Math.floor(t/8), w=t&7;
    if(w===0){ do{b=buf[p++]}while(b&0x80) } else if(w===2){ let l=0;mul=1; do{b=buf[p++]; l+=(b&0x7f)*mul; mul*=128}while(b&0x80); if(f===5)edges++; if(f===6)stacks++; p+=l } else if(w===1)p+=8; else if(w===5)p+=4; else throw new Error('wt '+w);
  }
}
console.log({nodes,edges,stacks});
