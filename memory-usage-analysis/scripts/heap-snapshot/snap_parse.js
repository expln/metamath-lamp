const {readAll,messages}=require(require('path').join(__dirname,'snap_common.js'));
const fs=require('fs');
let buf=readAll(process.argv[2]);
// First pass: count nodes and edges to size the typed arrays.
let NN=0, NE=0; { let first=true; for (const [s,e] of messages(buf)) { if(first){first=false;continue} NN++; let p=s;
  while(p<e){ let t=0,mul=1,b; do{b=buf[p++]; t+=(b&0x7f)*mul; mul*=128;}while(b&0x80); const f=Math.floor(t/8), w=t&7;
    if(w===0){ do{b=buf[p++]}while(b&0x80) } else if(w===2){ let l=0;mul=1; do{b=buf[p++]; l+=(b&0x7f)*mul; mul*=128}while(b&0x80); if(f===5)NE++; p+=l } else if(w===1)p+=8; else if(w===5)p+=4; } } }
console.error('nodes',NN,'edges',NE);
const ids=new Float64Array(NN), size=new Float64Array(NN), typ=new Int32Array(NN).fill(-1), cls=new Int32Array(NN).fill(-1), desc=new Int32Array(NN).fill(-1), coarse=new Uint8Array(NN);
const eStart=new Int32Array(NN+1), eRef=new Float64Array(NE), eName=new Int32Array(NE).fill(-1);
const two=[], one=[];
let ni=-1, ei=0, first=true;
const dec2=(s,e)=>buf.toString('utf16le',s,e), dec1=(s,e)=>buf.toString('latin1',s,e);
for (const [s,e] of messages(buf)) {
  if(first){first=false;continue}
  ni++; eStart[ni]=ei; let p=s;
  while(p<e){ let t=0,mul=1,b; do{b=buf[p++]; t+=(b&0x7f)*mul; mul*=128;}while(b&0x80);
    const f=Math.floor(t/8), w=t&7;
    if(w===0){ let v=0;mul=1; do{b=buf[p++]; v+=(b&0x7f)*mul; mul*=128}while(b&0x80);
      if(f===1)ids[ni]=v; else if(f===3)typ[ni]=v; else if(f===4)size[ni]=v; else if(f===8)cls[ni]=v; else if(f===9)coarse[ni]=v; else if(f===13)desc[ni]=v; else if(f===11){} }
    else if(w===2){ let l=0;mul=1; do{b=buf[p++]; l+=(b&0x7f)*mul; mul*=128}while(b&0x80); const q=p+l;
      if(f===2){typ[ni]=two.length; two.push(dec2(p,q))}
      else if(f===7){cls[ni]=one.length; one.push(dec1(p,q))}
      else if(f===12){desc[ni]=two.length; two.push(dec2(p,q))}
      else if(f===10){one.push(dec1(p,q))}
      else if(f===5){ // Edge
        let r=p; while(r<q){ let t2=0;mul=1; do{b=buf[r++]; t2+=(b&0x7f)*mul; mul*=128}while(b&0x80); const f2=Math.floor(t2/8),w2=t2&7;
          if(w2===0){let v=0;mul=1; do{b=buf[r++]; v+=(b&0x7f)*mul; mul*=128}while(b&0x80); if(f2===1)eRef[ei]=v; else if(f2===3)eName[ei]=v;}
          else if(w2===2){let l2=0;mul=1; do{b=buf[r++]; l2+=(b&0x7f)*mul; mul*=128}while(b&0x80); if(f2===2){eName[ei]=two.length; two.push(dec2(r,r+l2))} r+=l2}
        } ei++; }
      p=q; }
    else if(w===1)p+=8; else if(w===5)p+=4;
  }
}
eStart[NN]=ei; buf=null;
console.error('parsed',ni+1,ei,'two',two.length,'one',one.length);
// id -> index
const ord=new Uint32Array(NN); for(let i=0;i<NN;i++)ord[i]=i; ord.sort((a,b)=>ids[a]-ids[b]);
const sid=new Float64Array(NN); for(let i=0;i<NN;i++)sid[i]=ids[ord[i]];
const eTo=new Int32Array(NE);
for(let k=0;k<NE;k++){ const v=eRef[k]; let lo=0,hi=NN-1,f=-1; while(lo<=hi){const m=(lo+hi)>>>1; const x=sid[m]; if(x<v)lo=m+1; else if(x>v)hi=m-1; else {f=ord[m];break}} eTo[k]=f; }
console.error('resolved');
fs.writeFileSync('snap_strings.json', JSON.stringify({two,one}));
const out=(n,a)=>fs.writeFileSync('snap_'+n+'.bin', Buffer.from(a.buffer,a.byteOffset,a.byteLength));
out('size',size); out('typ',typ); out('cls',cls); out('desc',desc); out('coarse',coarse); out('eStart',eStart); out('eTo',eTo); out('eName',eName);
console.error('saved');
