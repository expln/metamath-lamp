const G=require(require('path').join(__dirname,'snap_load.js')); const fs=require('fs');
const N=G.N,E=G.eTo.length; const b=fs.readFileSync('rev.bin');
const rc=new Int32Array(b.buffer,b.byteOffset,N+1), rs=new Int32Array(b.buffer,b.byteOffset+4*(N+1),E), rk=new Int32Array(b.buffer,b.byteOffset+4*(N+1)+4*E,E);
const react=new Set(['memoizedState','baseState','lastRenderedState','memoizedProps','pendingProps','eagerState','action','hasEagerState']);
// find objects whose field 'preCtxData' or the target itself is held by react-named edges, within 2 hops
function reactRefs(t,label){ const res={};
  const lvl1=[]; for(let p=rc[t];p<rc[t+1];p++) lvl1.push([rs[p],G.ename(rk[p])]);
  for(const [u,en] of lvl1){ if(react.has(en)) res[`direct .${en}`]=(res[`direct .${en}`]||0)+1;
    for(let p=rc[u];p<rc[u+1];p++){ const en2=G.ename(rk[p]); if(react.has(en2)) { const k=`(obj).${en} <- .${en2}`; res[k]=(res[k]||0)+1 } } }
  console.log(label,'#'+t, res); }
reactRefs(797556,'mmScope A (text #8673454, ctx #91609)');
reactRefs(9587305,'mmScope B (text #10633880, ctx #4032707)');
reactRefs(91609,'preCtxData A');
reactRefs(4032707,'preCtxData B');
