const R=require('path').join(__dirname,'../../../src/metamath/');
const fs=require('fs');const P=require(R+'mm-utils/MM_parser.res.js'); const C=require(R+'mm-utils/MM_context.res.js');const S=require(R+'mm-utils/MM_substitution.res.js');
const g=()=>{for(let i=0;i<5;i++)global.gc();return process.memoryUsage().heapUsed/1e6|0};
let ctx=(function(){return structuredClone(C.loadContext(P.parseMmFile(fs.readFileSync((process.env.SET_MM||'set.mm'),'utf8'))[0]))})();
let a=g(); console.log('ctx',a);
let frms=S.prepareFrmSubsData(ctx); console.log('frms +',g()-a);
