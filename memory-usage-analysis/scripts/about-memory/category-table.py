import gzip,json,re,collections,glob,os,sys
def cat(p):
    if p.startswith('explicit/workers'): return 'worker'
    if 'string(length=519' in p: return 'set.mm text string'
    if '/strings/' in p:
        return 'strings ' + ('two-byte' if 'two-byte' in p else 'latin1')
    m=re.search(r'class\((\w+)\)/objects/(gc-heap|gc-buffers/\w+)',p)
    if m: return f"{m.group(1)} {m.group(2)}" if m.group(1) in('Object','Array','Function') else 'other JS objects'
    if '/dom/' in p: return 'DOM'
    if 'unused' in p: return 'GC unused/free'
    return 'other'
rows={}
for f in sorted(glob.glob(os.path.join(sys.argv[1],'*.json.gz'))):
    d=json.load(gzip.open(f)); a=collections.defaultdict(int)
    for r in d['reports']:
        if 'expln' in r['process']:
            if r['path']=='resident': a['RESIDENT']+=r['amount']
            elif r['path'].startswith('explicit/') and r['units']==0: a[cat(r['path'])]+=r['amount']
    rows[os.path.basename(f)[:-8].replace('_minimized','_m')]=a
names=list(rows); keys=sorted({k for a in rows.values() for k in a}, key=lambda k:-rows[names[-1]].get(k,0))
print(f"{'':28s}"+''.join(f"{n[:9]+n[-2:] if n.endswith('_m') else n[:11]:>12s}" for n in names))
for k in keys: print(f"{k:28s}"+''.join(f"{rows[n].get(k,0)/2**20:12.0f}" for n in names))
