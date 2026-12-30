#!/usr/bin/env python3
"""report3.py -- the tables of comparison.md, from the data of the runs at 068d9d233."""
import json,statistics as S,glob,re,collections
C=['friendship','coins','denominated_coins','bonds']; T=['Friendship','Coins','Denominated Coins','Bonds']
O='/root/perf/out/'; J=json.load(open(O+'run33.json')); med=lambda v:S.median(v)
P={c:json.load(open(f'{O}peract3_{c}.json')) for c in C}; n=lambda x:f'{x:,}'
D=collections.defaultdict(list)
for f in sorted(glob.glob(O+'c33_[123].log')):
    buf=[]
    for l in open(f):
        a,w,u,mb,e=l.rstrip('\n').split('\t'); assert e=='0'
        if a.startswith('repl:'): buf.append((a.split(':')[1],float(w)))
        else:
            s=dict(buf); buf=[]; w=float(w); k=a
            D[k,'all'].append(w); D[k,'noplay'].append(w-sum(v for q,v in s.items() if q.startswith('play')))
            D[k,'nocheck'].append(w-sum(v for q,v in s.items() if q.startswith('play') or q=='compile_contract'))
            D[k,'check'].append(s.get('compile_contract',0))
            for q,v in s.items(): D[k,'s:'+q].append(v)
def row(name,f): print('| '+name+' | '+' | '.join(f(c) for c in C)+' |')
def head(): print('| | '+' | '.join(T)+' |\n|---|---|---|---|---|')
s1=lambda v:f'{med(v):.1f} s'
G={'friendship':.12,'coins':.16,'denominated_coins':.21,'bonds':.25}
new=lambda c,k='app':[a+b for a,b in zip(D[f'new:{c}:term','all'],D[f'new:{c}:{k}','all'])]
old=lambda c,k:D[f'old:{c}:cascade',k]
print('## COMPILE'); head()
row('Original, with its check',lambda c:s1(old(c,'noplay')))
row('New, with its check',lambda c:s1([x+G[c] for x in new(c)]))
row('Original, without its check',lambda c:s1(old(c,'nocheck')))
row('New, without its check',lambda c:s1(new(c)))
row('New, without its check, agent only',lambda c:s1(new(c,'plain')))
row('The check, original',lambda c:s1(old(c,'check')))
row('The check, new',lambda c:f'{G[c]:.2f} s')
row('Plays, original',lambda c:s1([a-b for a,b in zip(old(c,'all'),old(c,'noplay'))]))
row('Reading the contract (as_read), original',lambda c:s1(old(c,'s:as_read')))
print('\n## RUN'); head(); 
N={c:len(P[c]['rows']) for c in C}
sp=[]
def w(c,s,k): v=[x['wall'] for x in J[f'{c}/{s}/{k}']]; sp.append((max(v)/min(v),c,s,k)); return v
for s,l in(('old','original'),('new','new')): row('Reductions of the course, '+l,lambda c:n(P[c]['total'][s][0]))
for s,l in(('old','original'),('new','new')): row('Messages of the course, '+l,lambda c:n(P[c]['total'][s][1]))
for s,l in(('old','original'),('new','new')): row('Load, '+l,lambda c:s1(w(c,s,'load')))
print(sorted(set(k.split('/')[2] for k in J))); print(max(sp))
print(sum(P[c]['total']['old'][0] for c in C),sum(P[c]['total']['new'][0] for c in C))
print('\n## ACTS')
for c,t in zip(C,T):
    print(f'\n### {t}\n\n| Act | Reductions, original | Reductions, new | Messages, original | Messages, new |\n|---|---|---|---|---|')
    for l,a,x,b,y in P[c]['rows']: print(f'| {l} | {n(a)} | {n(b)} | {x} | {y} |')
    o,q=P[c]['total']['old'],P[c]['total']['new']; print(f'| **The whole course** | {n(o[0])} | {n(q[0])} | {o[1]} | {q[1]} |')
