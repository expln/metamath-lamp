import gzip,json,re,collections,glob,os,sys
MB=lambda x:f"{x/2**20:7.0f}"
files=sorted(glob.glob(os.path.join(sys.argv[1],'*.json.gz')))
for f in files:
    d=json.load(gzip.open(f))
    name=os.path.basename(f)[:-8]
    by=collections.defaultdict(lambda: collections.defaultdict(int))
    for r in d['reports']:
        p=r['process']; path=r['path']
        key=None
        if 'expln.github.io' in p: key='LAMP'
        elif p.startswith('Main Process'): key='MAIN'
        else: continue
        b=by[key]
        if path in('resident','heap-allocated','resident-unique'): b[path]+=r['amount']
        if path.startswith('explicit/') and r['units']==0 and r['kind'] in (0,1):
            b['explicit']+=r['amount']
            if path.startswith('explicit/workers/'): b['workers']+=r['amount']
            elif path.startswith('explicit/window-objects/'): b['window']+=r['amount']
            elif path.startswith('explicit/heap-unclassified'): b['heap-uncl']+=r['amount']
            else: b['other']+=r['amount']
    L=by['LAMP'];M=by['MAIN']
    print(f"{name:52s} LAMP res{MB(L['resident'])} expl{MB(L['explicit'])} window{MB(L['window'])} workers{MB(L['workers'])} uncl{MB(L['heap-uncl'])} other{MB(L['other'])} | MAIN res{MB(M['resident'])} expl{MB(M['explicit'])}")
