#!/usr/bin/env python3
"""grow.py KIND -- the reductions of one more act, as the state grows: notes held, notes paid at once, contacts, holdings of different issuers."""
import sys,subprocess,re
sys.path.insert(0,'/root/perf/bin'); import course
from concurrent.futures import ThreadPoolExecutor
def two(k,who='[alice,bob]'):
    k.who=who; n=len(k.lab); return [k.goals(n-1),k.goals(n)]
def notes(n,m=1):
    k=course.Course('coins'); k.join('alice'); k.join('bob'); k.acq_('alice','bob'); k.issue('alice','coin',n); k.pay('alice','bob','alice','coin',1); k.pay('alice','bob','alice','coin',m); return two(k)
def contacts(n,c='friendship'):
    ps=[f'p{i}' for i in range(n)]; k=course.Course(c); k.join('alice')
    for p in ps: k.join(p)
    for p in ps: k.acq_('alice',p)
    if c=='friendship': k.befriend('alice',ps[0])
    else: k.issue('alice','coin',5); k.pay('alice',ps[0],'alice','coin',1); k.pay('alice',ps[0],'alice','coin',1)
    return two(k,'['+','.join(['alice']+ps)+']')
def issuers(n):
    ps=[f'p{i}' for i in range(n)]; k=course.Course('coins'); k.join('alice')
    for p in ps: k.join(p); k.acq_('alice',p); k.issue(p,'coin',5); k.pay(p,'alice',p,'coin',2)
    k.issue('alice','coin',5); k.pay('alice',ps[0],'alice','coin',1); k.pay('alice',ps[0],'alice','coin',1); return two(k,'['+','.join(['alice']+ps)+']')
K={'notes':('coins',lambda x:notes(x),(5,20,80)),'paid':('coins',lambda x:notes(100,x),(1,10,50)),'contacts':('friendship',contacts,(1,4,12)),'contacts_coins':('coins',lambda x:contacts(x,'coins'),(1,4,12)),'issuers':('coins',issuers,(1,4,8))}
c,f,xs=K[sys.argv[1]]
def one(a):
    x,side=a; g=[p[side=='new'] for p in f(x)]
    o=subprocess.run(['timeout','100','/root/perf/bin/go.sh',side,c]+g,capture_output=True,text=True).stdout
    r=[int(v) for v in re.findall(r'^reductions (\d+)',o,re.M)]; m=[int(v) for v in re.findall(r'messages\((\d+)\)',o)]
    return (r[1]-r[0],m[1]-m[0],r[1]) if len(r)==2==len(m) else o[-300:]
with ThreadPoolExecutor(3) as e: R=dict(zip([(x,s) for x in xs for s in ('old','new')],e.map(one,[(x,s) for x in xs for s in ('old','new')])))
print('==',sys.argv[1])
for x in xs: print(x,'old',R[x,'old'],'new',R[x,'new'])
