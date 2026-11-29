import gzip,json,re,collections,glob,os,sys
def short(p):
    p=re.sub(r'top\(.*?\)/active/window\(.*?\)/js-realm\(.*?\)','[W]',p)
    p=re.sub(r'top\(.*?\)/js-zone\(.*?\)','[Z]',p)
    p=re.sub(r'top\(.*?\)/active/window\(.*?\)','[WIN]',p)
    p=re.sub(r'worker\(.*?\)','worker',p)
    p=re.sub(r'string\(length=(\d+), copies=(\d+), "(.{0,30}).*?"\)',r'string(len=\1,copies=\2,"\3")',p,flags=re.S)
    p=re.sub(r'js-zone\(0x[0-9a-f]+\)','js-zone',p); p=re.sub(r'js-realm\(.*?\)','js-realm',p)
    return p.replace('\n',' ')
for f in sys.argv[1:]:
    d=json.load(gzip.open(f)); print('=====',os.path.basename(f))
    agg=collections.defaultdict(int)
    for r in d['reports']:
        if 'expln' in r['process'] and r['path'].startswith('explicit/') and r['units']==0:
            agg[short(r['path'])]+=r['amount']
    for k,v in sorted(agg.items(),key=lambda x:-x[1])[:int(os.environ.get('N','25'))]:
        print(f"{v/2**20:8.1f} MB  {k[:200]}")
