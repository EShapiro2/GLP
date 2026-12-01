#!/usr/bin/env python3
"""replay.py --- the measures and the replay page of the Bonds market's records
(programs/sglp/lbm/bonds/record.sh; simulation/Bonds/<date>/persons_<n>/).

  python3 -I programs/sglp/lbm/bonds/replay.py --measures <record>     the record's measures, as JSON
  python3 -I programs/sglp/lbm/bonds/replay.py <out.html> <record> ...  a self-contained page replaying the records

From a record's 1.log: each person's holdings over time (coins by issuer, coins held in escrow,
contacts), the acts that took effect and those refused (a refusal is the platform's refused(...)
of the act within a minute of its request), and the goods given: a purchase completed, by Pay
issuer of the seller's price in the seller's coins, or by an escrow deposit of the price released
to the seller in full.  Handing over the good is not an act of the contract (Coins:3 Pricing is the
persons' policy); the page and the measures record it.  The prices are Bonds_sglp.glp's mk_price."""
import json,re,sys,os,collections
DUE=dict(zip(['alice','bob','carol','dave','erin','frank','grace','heidi','ivan','judy'],[(1,4),(2,5),(1,3),(2,4),(1,5),(2,3),(1,4),(2,5),(1,3),(2,4)]))
GOODS=dict(zip(['alice','bob','carol','dave','erin','frank','grace','heidi','ivan','judy'],
 [('apples',2),('bread',3),('milk',1),('eggs',2),('cheese',4),('fish',3),('honey',2),('jam',1),('nuts',2),('tea',3)]))
NOTE=re.compile(r'note\((\w+), coin, -?\w+\)'); BOND=re.compile(r'note\((\w+), bond\((\d+)\), -?\w+\)'); ESC=re.compile(r'escrow_note\((\w+), coin, ')
def parse_act(act):
    k=act.split('(')[0]; body=act[len(k)+1:-1]
    ids=re.findall(r'\[([^\]]*)\]',body); ids=[x.strip() for x in ids[0].split(',')] if ids and ids[0] else []
    flat=[x.strip() for x in re.sub(r'speech\(.*?\), \w+\)','COND',re.sub(r'\[[^\]]*\]','L',body)).split(',')]
    return k,flat,ids
def cause(k,f,who,why):
    """The cause of a refusal, a classification from the act, who refused it and the reason: a Redeem
    refused with no atom missing at the issuer is a guess at a coin the issuer did not hold; an act refused
    for a missing knows(...), and a Release (refused with no reason given; the holder's view lacks knowing
    the beneficiary), is missing knowing; a Swap refused by the other side is that side short of its own
    coins; the rest are too early or on an out-of-date view."""
    if k in ('redeem_bond','redeem_bond_against_bond') and "le(num('Day')" in why: return 'bond not mature'
    if k.startswith('redeem') and why.startswith('unable([], [], [])'): return 'redeem guessed wrong'
    if 'knows(' in why or k=='release': return 'missing knowing'
    if k=='acquaint': return 'too early or out of date'
    if k=='swap' and who!=f[0]: return 'partner short'
    return 'too early or out of date'
def run(name,log):
    L=[l.rstrip('\n').split('\t') for l in open(log)]
    end=float([x for x in L if x and x[0]][-1][0]); L=[x for x in L if len(x)==4]
    names=[]; snaps={}; lastk={}
    req=[]; ref=collections.defaultdict(list)
    for t,a,ty,term in L:
        t=float(t)
        m=re.match(r'view\((\w+), \[(.*?)\], ',term)
        if ty=='output' and m:
            p=m.group(1)
            if p not in snaps: snaps[p]=[]; names.append(p)
            c=collections.Counter(NOTE.findall(m.group(2))); e=collections.Counter(ESC.findall(m.group(2)))
            kn=sorted(set(re.findall(r'knows\((\w+)\)',m.group(2)))-{p})
            bd=collections.Counter('%s:%s'%x for x in BOND.findall(m.group(2)))
            key=(tuple(sorted(c.items())),tuple(sorted(e.items())),tuple(kn),tuple(sorted(bd.items())))
            if lastk.get(p)!=key: lastk[p]=key; snaps[p].append([round(t,1),dict(c),dict(e),kn,dict(bd)])
        if ty=='Request?' and term.startswith('propose('): req.append((t,a,term[8:-1]))
        if ty=='output' and term.startswith('refused('):
            r=re.match(r'refused\((.*), (\w+), (unable.*|declined.*)\)$',term)
            if r: ref[r.group(1)].append((t,r.group(2),r.group(3)))
    names=sorted(names,key=lambda n:list(GOODS).index(n))
    ev=[]; deals=[]; goods=[]; causes=collections.Counter()
    for t,a,act in req:
        k,f,ids=parse_act(act)
        if k=='establish': continue
        hit=[x for x in ref.get(act,[]) if t-1e-9<=x[0]<t+60]
        ok=not hit
        if hit: ref[act].remove(hit[0]); causes[cause(k,f,hit[0][1],hit[0][2])]+=1
        e={'t':round(t,1),'ok':int(ok),'k':k}
        if k=='acquaint': e.update(a=f[0],b=f[1])
        elif k=='introduce': e.update(a=f[1],b=f[0],c=f[2])          # a introduces c to b
        elif k=='issue': e.update(a=f[0],n=len(ids),ty=f[1])
        elif k=='swap': e.update(a=f[0],b=f[1],n=int(f[5]),ty=f[7])
        elif k=='redeem_bond': e.update(a=f[0],b=f[1],d=int(f[2]),c=f[4])            # a redeems a b-bond due d against a c-coin
        elif k=='redeem_coin_against_bond': e.update(a=f[0],b=f[1],c=f[3],d=int(f[4]))  # a redeems a b-coin against a c-bond due d
        elif k=='redeem_bond_against_bond': e.update(a=f[0],b=f[1],d=int(f[2]),c=f[4],d2=int(f[5]))
        elif k=='pay': e.update(a=f[0],b=f[1],c=f[2],n=len(ids))      # a pays b c-coins
        elif k=='pay_issuer': e.update(a=f[0],b=f[1],n=len(ids))
        elif k=='deposit': e.update(a=f[0],e=f[1],b=f[6],n=len(ids))   # a deposits with e for b
        elif k in('release','return'): e.update(e=f[0],b=f[1],a=f[4],n=len(ids))
        elif k=='redeem': e.update(a=f[0],b=f[1],c=f[3])               # a redeems a b-coin against a c-coin
        ev.append(e)
        if not ok: continue
        if k=='pay_issuer' and f[0]!=f[1] and GOODS.get(f[1],('',0))[1]==len(ids):
            goods.append({'t':e['t'],'seller':f[1],'buyer':f[0],'good':GOODS[f[1]][0],'how':'paid'})
        if k=='deposit':
            deals.append({'buyer':f[0],'seller':f[6],'agent':f[1],'n':len(ids),'left':set(ids),'ret':False,'t':e['t']})
        if k in('release','return'):
            for d in deals:
                if ids and ids[0] in d['left'] and d['agent']==f[0] and not d.get('done'):
                    d['left'].discard(ids[0])
                    if k=='return': d['ret']=True
                    if not d['left']:
                        if not d['ret'] and GOODS.get(d['seller'],('',0))[1]==d['n']:
                            goods.append({'t':e['t'],'seller':d['seller'],'buyer':d['buyer'],'good':GOODS[d['seller']][0],'how':'escrow'})
                        d['done']=e['t']
                    break
    ev.sort(key=lambda e:e['t']); goods.sort(key=lambda g:g['t'])
    # measures
    eff=collections.Counter(e['k'] for e in ev if e['ok']); rf=collections.Counter(e['k'] for e in ev if not e['ok'])
    fin={p:snaps[p][-1] for p in names}
    issued=sum(e['n'] for e in ev if e['k']=='issue' and e['ok'] and e['ty']=='coin')
    bonds_issued=sum(e['n'] for e in ev if e['k']=='issue' and e['ok'] and e['ty'].startswith('bond'))
    held=sum(sum(fin[p][1].values())+sum(fin[p][2].values()) for p in names)
    bonds_held=sum(sum(fin[p][4].values()) for p in names)
    invested=sum(1 for e in ev if e['k']=='swap' and e['ok'] and e['ty'].startswith('bond'))
    return {'name':name,'names':names,'goods_table':{p:GOODS[p] for p in names},'due':{p:DUE[p] for p in names},'end':round(end,1),
      'snaps':[snaps[p] for p in names],'ev':ev,'goods':goods,
      'm':{'effect':dict(eff),'refused':dict(rf),'issued':issued,'held_end':held,
           'deals':len(deals),'deals_released':sum(1 for d in deals if d.get('done') and not d['ret']),'deals_returned':sum(1 for d in deals if d['ret']),
           'goods':len(goods),'goods_escrow':sum(1 for g in goods if g['how']=='escrow'),'refused_by_cause':dict(causes),
           'bonds_issued':bonds_issued,'bonds_held_end':bonds_held,'bonds_bought':invested,
           'bonds_redeemed':eff.get('redeem_bond',0),'bonds_rolled':eff.get('redeem_bond_against_bond',0),'coins_for_bonds':eff.get('redeem_coin_against_bond',0)}}

def main():
    a=sys.argv[1:]
    if len(a)==2 and a[0]=='--measures':
        r=run(os.path.basename(os.path.normpath(a[1])),os.path.join(a[1],'1.log'))
        json.dump(dict(r['m'],persons=len(r['names']),days=round(r['end']/86400,2)),sys.stdout,indent=1); print(); return 0
    if len(a)>=2 and a[0].endswith('.html'):
        runs=[]
        for d in a[1:]:
            r=run(os.path.basename(os.path.normpath(d)),os.path.join(d,'1.log')); runs.append(r)
        t=open(os.path.join(os.path.dirname(os.path.abspath(__file__)),'replay.html.in')).read()
        open(a[0],'w').write(t.replace('__RUNS__',json.dumps(runs,separators=(',',':'))))
        print(a[0]); return 0
    print(__doc__,file=sys.stderr); return 2
if __name__=='__main__': sys.exit(main())
