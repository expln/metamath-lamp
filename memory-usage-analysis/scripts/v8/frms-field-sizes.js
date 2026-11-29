const R=require('path').join(__dirname,'../../../src/metamath/');
const fs=require('fs');const P=require(R+'mm-utils/MM_parser.res.js'); const C=require(R+'mm-utils/MM_context.res.js');const S=require(R+'mm-utils/MM_substitution.res.js');
const g=()=>{for(let i=0;i<5;i++)global.gc();return process.memoryUsage().heapUsed/1e6|0};
let ctx=(function(){return structuredClone(C.loadContext(P.parseMmFile(fs.readFileSync((process.env.SET_MM||'set.mm'),'utf8'))[0]))})();
let frms=S.prepareFrmSubsData(ctx);
let a=g(),b; console.log('ctx+frms',a);
for (const k of ['subs','constParts','varGroups','frmConstParts','hypsE']) { frms.all.forEach(f=>{f[k]=null}); b=g(); console.log(k, a-b); a=b; }
