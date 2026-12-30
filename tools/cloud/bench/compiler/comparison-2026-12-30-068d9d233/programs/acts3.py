#!/usr/bin/env python3
"""acts3.py -- the time and the reductions of one Swap, one Redeem and one redemption of a bond: twenty of each after the same state, less the state, median of three, one run at a time."""
import sys,statistics as S
sys.path.insert(0,'/root/perf/bin'); import course
src=open('/root/perf/bin/run3.py').read(); ns={'__name__':'x'}; exec(src[:src.index('res={}')].replace('R=int(sys.argv[1]) if len(sys.argv)>1 else 3;','R=3;'),ns); go=ns['go']
J=20
def start(c):
    k=course.Course(c); k.who='[alice,bob]'; a,b='alice','bob'
    k.join(a); k.join(b)
    if c=='bonds': k.time(a,1); k.time(b,1)
    k.acq_(a,b); k.issue(a,'coin',25); k.issue(b,'coin',25); k.swap(a,b,'coin',1,'coin',1); return k
def swap(k):
    for i in range(J): k.swap('alice','bob','coin',1,'coin',1)
def redeem(k):
    for i in range(J): k.red('alice','bob')
def bonds(k):
    for i in range(J//2): k.redcb('alice','bob',0); k.redb('alice','bob',0)
for lab,c,pre,f in (('Swap of Coins','coins',lambda k:None,swap),('Swap of Bonds','bonds',lambda k:None,swap),('Redeem of Coins','coins',lambda k:k.swap('alice','bob','coin',J,'coin',J),redeem),('Redeem bond, and coin against bond','bonds',lambda k:k.issue('bob','bond(0)',3),bonds)):
    k=start(c); pre(k); n=len(k.lab); f(k); out=[]
    for s in ('old','new'):
        r=[(go(s,c,[k.goals(n)[s=='new']]),go(s,c,[k.goals()[s=='new']])) for _ in range(3)]
        t=[(y['wall']-x['wall'])/J*1000 for x,y in r]; x,y=r[0]
        out.append(f"{s}: {S.median(t):.0f} ms ({min(t):.0f}-{max(t):.0f}), {(y['red']-x['red'])/J:.0f} red, {(y['msg']-x['msg'])/J:.1f} msg")
    print(lab,'|',' | '.join(out),flush=True)
