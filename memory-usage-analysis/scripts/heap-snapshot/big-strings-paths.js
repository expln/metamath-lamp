const G=require(require('path').join(__dirname,'snap_load.js'));
console.log('reachable',G.bfs(),'of',G.N);
const big=[]; for(let i=0;i<G.N;i++) if(G.size[i]>20e6) big.push(i);
big.sort((a,b)=>G.size[b]-G.size[a]);
for(const i of big){ console.log('\n###',G.label(i),(G.size[i]/2**20).toFixed(0),'MB'); console.log('   '+G.path(i)); }
