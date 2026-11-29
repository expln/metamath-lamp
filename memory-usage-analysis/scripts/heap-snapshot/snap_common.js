// Streaming decoder for Firefox .fxsnapshot (gzip; varint-length-delimited protobuf messages: Metadata, root Node, Nodes...)
const fs=require('fs'), zlib=require('zlib');
function readAll(path){ return zlib.gunzipSync(fs.readFileSync(path)); }
function* messages(buf){
  let p=0; const n=buf.length;
  while(p<n){ let len=0,mul=1,b; do{b=buf[p++]; len+=(b&0x7f)*mul; mul*=128;}while(b&0x80); yield [p,p+len]; p+=len; }
}
module.exports={readAll,messages};
