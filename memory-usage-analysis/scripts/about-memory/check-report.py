import gzip, json, sys, re, collections
d=json.load(gzip.open(sys.argv[1]))
print('version',d.get('version'),'hasMozMallocUsableSize',d.get('hasMozMallocUsableSize'),'reports',len(d['reports']))
procs=collections.defaultdict(dict)
for r in d['reports']:
    p=r['process']
    if r['path'] in ('resident','explicit') or (r['path']=='heap-allocated'): procs[p][r['path']]=procs[p].get(r['path'],0)+r['amount']
    if r['path'].startswith('explicit/') and r['units']==0: procs[p]['explicit_sum']=procs[p].get('explicit_sum',0)+r['amount']
for p,v in procs.items(): print(f"{p[:70]:70s}", {k:f"{x/2**20:.0f}MB" for k,x in v.items()})
mm=[r for r in d['reports'] if 'lamp' in r['path'].lower() or 'metamath' in r['path'].lower()]
print('mm-lamp related paths:',len(mm)); 
for r in sorted(mm,key=lambda r:-r['amount'])[:8]: print(r['process'][:30], r['path'][:150], r['amount']//2**20,'MB')
