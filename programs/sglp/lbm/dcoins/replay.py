#!/usr/bin/env python3
"""replay.py --- the measures and the replay page of the Denominated Coins market's records
(programs/sglp/lbm/dcoins/record.sh; simulation/DCoins/<date>/persons_<n>/).

  python3 -I programs/sglp/lbm/dcoins/replay.py --measures <record>     the record's measures, as JSON
  python3 -I programs/sglp/lbm/dcoins/replay.py <out.html> <record> ...  a self-contained page replaying the records

From a record's 1.log: each person's holdings over time (coins by issuer, coins held in escrow,
contacts), the acts that took effect and those refused (a refusal is the platform's refused(...)
of the act within a minute of its request), and the goods given: a purchase completed, by Pay
issuer of the seller's price in the seller's coins, or by an escrow deposit of the price released
to the seller in full.  Handing over the good is not an act of the contract (Coins:3 Pricing is the
persons' policy, Denominated Coins:3 Pricing); the page and the measures record it.  The prices, in
Dollars, are DCoins_sglp.glp's mk_price, one Dollar a coin."""
import json,re,sys,os,collections
# Each person's (silly) service: a short label, the price in Dollars (= own coins), what the buyer asks
# for and what the seller does --- gen.py's GOODS, the prices its mk_price.
GOODS=dict(zip(['alice','bob','carol','dave','erin','frank','grace','heidi','ivan','judy'],
 [('sneeze',2),('drive',3),('anthem',1),('dog walk',2),('blockchain',4),('laugh',3),('sandwich',2),('hum',1),('plant name',2),('GPS',3)]))
ASK=dict(zip(GOODS,['sneeze on cue','drive me round the block','sing the anthem backwards','walk my imaginary dog','explain blockchain to my grandmother',
 'laugh at my worst joke','guard my sandwich','hum while I work','name my plant','pretend to be my GPS']))
DOES=dict(zip(GOODS,['sneezes on cue','drives round the block','sings the anthem backwards','walks the imaginary dog','explains blockchain to the grandmother',
 'laughs at the worst joke','guards the sandwich','hums along','names the plant','pretends to be the GPS']))
def screen(p,atoms,pend):
    c=collections.Counter(NOTE.findall(atoms)); e=sum(collections.Counter(ESC.findall(atoms)).values())
    own=c.pop(p,0); o=', '.join('%d %s'%(v,k) for k,v in sorted(c.items()))
    return 'screen: %d own coins%s%s%s'%(own,', holds '+o if o else '',', %d in escrow'%e if e else '',' · waiting for: '+pend if pend else '')
NOTE=re.compile(r'note\((\w+), coin, dollar, -?\w+\)'); ESC=re.compile(r'escrow_note\((\w+), coin, dollar, ')
def parse_act(act):
    k=act.split('(')[0]; body=act[len(k)+1:-1]
    ids=re.findall(r'\[([^\]]*)\]',body); ids=[x.strip() for x in ids[0].split(',')] if ids and ids[0] else []
    flat=[x.strip() for x in re.sub(r'speech\(.*?\), \w+\)','COND',re.sub(r'\[[^\]]*\]','L',body)).split(',')]
    return k,flat,ids
def cause(k,f,who,why):
    """The cause of a refusal, from the act, who refused it and the reason."""
    if k=='redeem' and why.startswith('unable([], [], [])'): return 'redeem guessed wrong'
    if 'knows(' in why or k=='release': return 'knowing one way'
    if k=='acquaint': return 'too early or out of date'
    if k=='swap' and who!=f[0]: return 'partner short'
    return 'too early or out of date'
def run(name,log):
    L=[l.rstrip('\n').split('\t') for l in open(log)]
    end=float([x for x in L if x and x[0]][-1][0]); L=[x for x in L if len(x)==4]
    names=[]; snaps={}; lastk={}; who={}; msgs=[]
    req=[]; ref=collections.defaultdict(list)
    for t,a,ty,term in L:
        t=float(t)
        m=re.match(r'view\((\w+), \[(.*?)\], ',term)
        if ty=='output' and m:
            p=m.group(1); who[a]=p
            if p not in snaps: snaps[p]=[]; names.append(p)
            c=collections.Counter(NOTE.findall(m.group(2))); e=collections.Counter(ESC.findall(m.group(2)))
            kn=sorted(set(re.findall(r'knows\((\w+)\)',m.group(2)))-{p})
            key=(tuple(sorted(c.items())),tuple(sorted(e.items())),tuple(kn))
            if lastk.get(p)!=key: lastk[p]=key; snaps[p].append([round(t,1),dict(c),dict(e),kn])
        if ty=='Request?' and term.startswith('propose('): req.append((t,a,term[8:-1]))
        if ty=='output' and term.startswith('refused('):
            r=re.match(r'refused\((.*), (\w+), (unable.*|declined.*)\)$',term)
            if r: ref[r.group(1)].append((t,r.group(2),r.group(3)))
    names=sorted(names,key=lambda n:list(GOODS).index(n))
    # the messages, in words, for the small runs: each person's requests and answers and what the app shows it,
    # leaving out the refused Establish a person asks for only to see its screen again
    if len(names)<=3:
        seen_est=set(); last_scr={}
        for t,a,ty,term in L:
            p=who.get(a,a); t=round(float(t),1)
            if ty=='Request?' and term.startswith('propose(establish('):
                if p in seen_est: continue
                seen_est.add(p)
            if ty=='output' and term.startswith('refused(establish('): continue
            m=re.match(r'view\((\w+), \[(.*?)\], \[(.*?)\], \[(.*?)\]',term)
            if ty=='output' and m:
                txt=screen(m.group(1),m.group(2),m.group(4))
                if last_scr.get(p)==txt: continue
                last_scr[p]=txt
            else: txt=term
            msgs.append([t,p,ty,txt[:300]])
    ev=[]; deals=[]; goods=[]; causes=collections.Counter()
    for t,a,act in req:
        k,f,ids=parse_act(act)
        if k=='establish': continue
        if k=='first_issue': k='issue'
        hit=[x for x in ref.get(act,[]) if t-1e-9<=x[0]<t+60]
        ok=not hit
        if hit: ref[act].remove(hit[0]); causes[cause(k,f,hit[0][1],hit[0][2])]+=1
        e={'t':round(t,1),'ok':int(ok),'k':k,'raw':act}
        if k=='acquaint': e.update(a=f[0],b=f[1])
        elif k=='introduce': e.update(a=f[1],b=f[0],c=f[2])          # a introduces c to b
        elif k=='issue': e.update(a=f[0],n=len(ids))
        elif k=='swap': e.update(a=f[0],b=f[1],n=int(f[6]))
        elif k=='pay': e.update(a=f[0],b=f[1],c=f[2],n=len(ids))      # a pays b c-coins
        elif k=='pay_issuer': e.update(a=f[0],b=f[1],n=len(ids))
        elif k=='deposit': e.update(a=f[0],e=f[1],b=f[7],n=len(ids))   # a deposits with e for b
        elif k in('release','return'): e.update(e=f[0],b=f[1],a=f[5],n=len(ids))
        elif k=='redeem': e.update(a=f[0],b=f[1],c=f[4])               # a redeems a b-coin against a c-coin
        ev.append(e)
        if not ok: continue
        if k=='pay_issuer' and f[0]!=f[1] and GOODS.get(f[1],('',0))[1]==len(ids):
            goods.append({'t':e['t'],'seller':f[1],'buyer':f[0],'good':GOODS[f[1]][0],'does':DOES[f[1]],'how':'paid'})
        if k=='deposit':
            deals.append({'buyer':f[0],'seller':f[7],'agent':f[1],'n':len(ids),'left':set(ids),'ret':False,'t':e['t']})
        if k in('release','return'):
            for d in deals:
                if ids and ids[0] in d['left'] and d['agent']==f[0] and not d.get('done'):
                    d['left'].discard(ids[0])
                    if k=='return': d['ret']=True
                    if not d['left']:
                        if not d['ret'] and GOODS.get(d['seller'],('',0))[1]==d['n']:
                            goods.append({'t':e['t'],'seller':d['seller'],'buyer':d['buyer'],'good':GOODS[d['seller']][0],'does':DOES[d['seller']],'how':'escrow'})
                        d['done']=e['t']
                    break
    ev.sort(key=lambda e:e['t']); goods.sort(key=lambda g:g['t'])
    # measures
    eff=collections.Counter(e['k'] for e in ev if e['ok']); rf=collections.Counter(e['k'] for e in ev if not e['ok'])
    fin={p:snaps[p][-1] for p in names}
    issued=sum(e['n'] for e in ev if e['k']=='issue' and e['ok'])
    held=sum(sum(fin[p][1].values())+sum(fin[p][2].values()) for p in names)
    return {'name':name,'names':names,'goods_table':{p:GOODS[p] for p in names},'ask':{p:ASK[p] for p in names},'end':round(end,1),'msgs':msgs,
      'snaps':[snaps[p] for p in names],'ev':ev,'goods':goods,
      'm':{'effect':dict(eff),'refused':dict(rf),'issued':issued,'held_end':held,
           'deals':len(deals),'deals_released':sum(1 for d in deals if d.get('done') and not d['ret']),'deals_returned':sum(1 for d in deals if d['ret']),
           'goods':len(goods),'goods_escrow':sum(1 for g in goods if g['how']=='escrow'),'refused_by_cause':dict(causes)}}

def main():
    a=sys.argv[1:]
    if len(a)==2 and a[0]=='--measures':
        r=run(os.path.basename(os.path.normpath(a[1])),os.path.join(a[1],'1.log'))
        json.dump(dict(r['m'],persons=len(r['names']),minutes=round(r['end']/60,1)),sys.stdout,indent=1); print(); return 0
    if len(a)>=2 and a[0].endswith('.html'):
        runs=[]
        for d in a[1:]:
            r=run(os.path.basename(os.path.normpath(d)),os.path.join(d,'1.log')); runs.append(r)
        t=open(os.path.join(os.path.dirname(os.path.abspath(__file__)),'replay.html.in')).read()
        open(a[0],'w').write(t.replace('__RUNS__',json.dumps(runs,separators=(',',':'))))
        print(a[0]); return 0
    print(__doc__,file=sys.stderr); return 2
if __name__=='__main__': sys.exit(main())
