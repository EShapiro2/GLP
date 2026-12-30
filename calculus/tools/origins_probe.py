# orig.py TREE/SPHERE : each act of each contract, its origin by key in memory, found or not
import sys,os,time
R=sys.argv[1]; os.chdir(R); sys.path.insert(0,R+'/tools')
import gcsas,toglp
from collections import Counter
import inspect
NM=toglp.NM
w=gcsas.World(NM.names_in(os.path.join(toglp.ROOT,'gr')))
names=sorted(w.known) if hasattr(w,'known') else NM.names_in('gr')
t0=time.time(); tot=0; miss=[]
for n in names:
    try: gcsas.expand_schemas(w,n)
    except Exception as x: print('ERR',n,str(x)[:200])
for n in names:
    for e in w.sasx.get(n,[]):
        if e['kind']!='act': continue
        tot+=1
        first=e['label'].split('+')[0]; T=first.rsplit(':',1)[0]
        nm=e.get('names',{}).get(first) or e.get('oname',e['name'])
        c=[x for x in w.sasx.get(T,[]) if x['kind']=='act' and x['label'].split('+')[0]==first and (x.get('names',{}).get(first) or x.get('oname',x['name']))==nm]
        if len(c)!=1: miss.append((n,e['label'],e['name'],nm,len(c),e.get('voteact'),bool(e.get('of')),e.get('kinds')))
print(len(names),tot,len(miss),round(time.time()-t0))
for m in miss: print(m)
