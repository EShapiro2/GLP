#!/usr/bin/env python3
"""app_grow.py -- the new program with its app: load of each app, time of a payment, and the reductions of a payment as the contacts grow."""
import subprocess,re,time,statistics as S
from concurrent.futures import ThreadPoolExecutor
R=__import__('os').environ.get('NEWROOT','/home/user/wt/new')+'/glp_runtime'; O='../programs/vglp/cva/tmp.perf/s_'
def run(c,gs):
    t=time.monotonic(); o=subprocess.run(['bin/glp_repl_exe'],cwd=R,input='\n'.join([':limit 2000000000',f'{O}{c}/',':reductions']+gs+[':quit','']),capture_output=True,text=True).stdout
    return time.monotonic()-t,[int(x) for x in re.findall(r'^reductions (\d+)',o,re.M)],[len(x.split('committed(')) -1 for x in o.split('→')]
def goal(n,k):
    ps=[f'p{i}' for i in range(n)]
    s=['clock(1)','undertakes_it']
    for p in ps: s+=[f"press('Acquaint',[],[{p}])",f'has_atom(knows,[{p}])']
    s+=["press('Issue',[],[40,coin])",'has_atom(note,[alice,coin,40])']
    for i in range(k): s+=[f"press('Pay',[p0,alice,coin],[1])",f'has_atom(note,[alice,coin,{39-i}])']
    return 'scene(['+','.join([f"actor(alice,is_person,[{','.join(s)}])"]+[f'actor({p},is_person,[yes_to_all,clock(1),undertakes_it])' for p in ps])+']).'
for c in ('friendship','coins','denominated_coins','bonds'): print('load',c,'%.2f'%S.median(run(c,[])[0] for _ in range(3)))
a=[run('coins',[goal(1,2)])[0] for _ in range(3)]; b=[run('coins',[goal(1,22)])[0] for _ in range(3)]
print('a payment, ms: %.0f'%(1000*(S.median(b)-S.median(a))/20),a,b)
def g(n): return n,run('coins',[goal(n,2),goal(n,3)])[1:]
with ThreadPoolExecutor(3) as e:
    for n,(r,m) in e.map(g,(1,4,8)): print('contacts',n,'reductions of a payment',r[1]-r[0],r,m)
