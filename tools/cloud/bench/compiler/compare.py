#!/usr/bin/env python3
"""compare.py --- the performance of the compiler of contracts to vGLP, by short sGLP runs of the
platforms it prints and by the cascade, on one copy of GLP or on two in turn (IVMAT's plan of
2026-12-26, Udi approving, 15:34 UTC; IVMAT T2, sGLP_inbox 2026-12-26 15:36 UTC).

  python3 -I tools/cloud/bench/compiler/compare.py <out> <before> [<after>]
      [--reps <n>] [--only <case>,...] [--skip-check]
  python3 -I tools/cloud/bench/compiler/compare.py --acts <log> ...

<before> and <after> are the roots of two copies of GLP, each with its own compiler, runtime and
records of the cascade; with <before> alone the results are a baseline.  Run it with no other work
on the machine.  <out> is a new directory: results.json, every run; summary.md, the medians, and
with two copies before, after and the change in percent; and each run's log and output.

It first runs cascade.sh <contract> --check in each copy on the contracts of the cases, and stops
where one fails, since its platform.glp is then not what its compiler prints (--skip-check leaves
the times of the cascade out, and the check with them).  Then each case runs --reps times, 3 where
none is given, the copies in turn, over the platform of the copy, with the profiles and the
population transform.sh prints from the record's source over the copy's interface.glp.  Each run is
run.sh of the copy; its load is the same run until 1 second.

The measures of a run: wall and user seconds, of the run's REPL session and its draw's together;
the reductions, the tries, which are the goals taken from the queue, and the messages, which run.sh
prints; the acts taken and refused and the simulated
seconds from a request to its act, from the log (acts, below); the largest memory of a process of
it.  Per act taken is the run less its load, over the acts taken."""
import collections,filecmp,json,os,platform,re,statistics,subprocess,sys,time

CASES={ # name: (cascade record, the record of the run, its source, horizon)
 'Friendship':('Friendship','simulation/GSG/2026-11-14/village1','GSG_sglp.glp','6 hours'),
 'Coins':('Coins','simulation/Coins/2026-11-30/persons_10','Coins_sglp.glp','3 minutes'),
 'Denominated-Coins':('Denominated-Coins','simulation/DCoins/2026-11-30/persons_3','DCoins_sglp.glp','15 minutes'),
 'Bonds':('Bonds','simulation/Bonds/2026-12-01/persons_3','Bonds_sglp.glp','2 days')}
SEEDS=(1,2)
CASCADE=('friendship','groups','coins','bonds','children')
CASCADE_ONCE=('community_market',)

def split_top(s):
    """The arguments of s at depth 0."""
    out=[]; depth=begin=0
    for i,c in enumerate(s):
        if c in '([': depth+=1
        elif c in ')]': depth-=1
        elif c==',' and depth==0: out.append(s[begin:i].strip()); begin=i+1
    return out+[s[begin:].strip()]

def effect(act,came,gone):
    """The atoms, of those that came and went at one instant at each person of the views, that show
    the act taken: came and gone each give the atoms of a key.  The act's first argument is the key
    of the person who requests it."""
    k,xs=act[:act.index('(')],split_top(act[act.index('(')+1:-1]); me=xs[0]
    def c(p,x): return [(p,x)] if x in came[p] else []
    if k=='establish': return c(me,'identity')
    if k=='befriend': return c(me,f'friend({xs[1]})')
    if k=='unfriend': return [(me,f'friend({xs[1]})')] if f'friend({xs[1]})' in gone[me] else []
    notes=[x for x in xs if re.fullmatch(r'\[\d+(, \d+)*\]',x)]
    if not notes: sys.exit(f'compare.py: acts() has no reading of the act {act}')
    ids=set(re.findall(r'\d+',notes[0]))
    return [(me,x) for x in came[me]|gone[me] if ids&set(re.findall(r'\d+',x))]

def acts(log):
    """The acts requested in a log, by their outcome: taken and refused, each a count by the act's
    name; waits, the simulated seconds from the request to the act of each act taken, by the act's
    name; open, the requests with no outcome at the end; and unasked, the events of a repeated
    course (replay.py) that make a request and that no question of the platform took.

    The log is read an instant at a time, the lines of one simulated time.  An act is refused at the
    instant its person's screen shows its refusal.  It is taken at the instant the atoms of the views
    show it: establish by the person's identity; befriend and unfriend by friend; an act on notes by
    the change of an atom of its person that names one of them.  Of several requests that one change
    shows, the act taken is, of a befriending, the one the other approved then, and otherwise the
    first requested.  Two who know each other may acquaint again, and may be introduced, which
    changes no atom; so acquaint and introduce are taken at the instant the two know each other and
    the last view of the person who requests it lists it no more among the acts under way.

    A request is made at its event, where the log has the events of a repeated course, and otherwise
    at the instant it is answered."""
    pend=collections.defaultdict(list); taken=collections.Counter(); refused=collections.Counter(); waits=collections.defaultdict(list)
    lines=[p for p in (l.rstrip('\n').split('\t') for l in open(log)) if len(p)==4]
    events=collections.defaultdict(list); asked=collections.Counter()
    for t,a,ty,x in lines:
        if ty=='event' and x=='request': events[a].append(float(t))
    now=None; shown={}; no=collections.defaultdict(list); yes=set(); atoms=collections.defaultdict(set)
    def instant():
        came=collections.defaultdict(set); gone=collections.defaultdict(set); under_way={}
        for a,view in shown.items():
            f=split_top(view[5:-1]); under_way[a]=split_top(f[3][1:-1])
            new=set(split_top(f[1][1:-1])); came[f[0]]=new-atoms[f[0]]; gone[f[0]]=atoms[f[0]]-new; atoms[f[0]]=new
        for a,rs in no.items():
            for act in rs:
                e=next((e for e in pend[a] if e[0]==act),None)
                if e: refused[act.split('(')[0]]+=1; pend[a].remove(e)
        for _,_,_,a,e in sorted((not e[0].startswith('befriend(') or e[0] not in yes,e[1],i,a,e) for a,es in pend.items() for i,e in enumerate(es)):
            k=e[0].split('(')[0]
            if k in ('acquaint','introduce'):
                x,y=split_top(e[0][len(k)+1:-1])[-2:]; shows=[]
                if f'knows({y})' not in atoms[x] or e[0] in under_way.get(a,[e[0]]): continue
            else:
                shows=effect(e[0],came,gone)
                if not shows: continue
            pend[a].remove(e); taken[k]+=1; waits[k].append(now-e[1])
            if k=='befriend': x,y=split_top(e[0][9:-1]); shows=[(x,f'friend({y})'),(y,f'friend({x})')]
            for q,x in shows: came[q].discard(x); gone[q].discard(x)
        shown.clear(); no.clear(); yes.clear()
    for t,a,ty,x in lines:
        t=float(t)
        if t!=now: instant(); now=t
        if ty=='Request?':
            i=asked[a]; asked[a]+=1
            if x.startswith('propose('): pend[a].append((x[8:-1],events[a][i] if a in events else t))
        elif ty=='Approval' and x.endswith(', yes)'): yes.update(split_top(split_top(x[9:-1])[0].split('(',1)[1][:-1]))
        elif ty=='output' and x.startswith('refused('): no[a].append(split_top(x[8:-1])[0])
        elif ty=='output' and x.startswith('view('): shown[a]=x
    instant()
    return {'taken':dict(taken),'refused':dict(refused),'waits':dict(waits),'open':sum(map(len,pend.values())),
            'unasked':sum(len(v)-asked[a] for a,v in events.items())}

def timed(cmd,cwd,out):
    """Run cmd to its end, its output into the file out: its exit, wall and user seconds and the largest memory, in MB, of a process of it."""
    with open(out,'w') as f:
        t=time.monotonic(); p=subprocess.Popen(cmd,cwd=cwd,stdout=f,stderr=subprocess.STDOUT,stdin=subprocess.DEVNULL)
        _,st,ru=os.wait4(p.pid,0); w=time.monotonic()-t
    p.returncode=os.waitstatus_to_exitcode(st)
    return {'exit':p.returncode,'wall':round(w,2),'user':round(ru.ru_utime,2),'mb':round(ru.ru_maxrss/(1048576 if sys.platform=='darwin' else 1024))}

def shell(cmd,cwd):
    r=subprocess.run(cmd,cwd=cwd,stdout=subprocess.PIPE,stderr=subprocess.STDOUT,text=True)
    if r.returncode: sys.exit(f"compare.py: {' '.join(cmd)} failed in {cwd}:\n{r.stdout[-3000:]}")
    return r.stdout

def number(name,text):
    m=re.search(rf'^(?:.* )?{name} (\d+)(?: .*)?$',text,re.M); return int(m[1]) if m else None

def sglp_run(tree,case,printed,seed,until,stem):
    cas=CASES[case][0]; log=stem+'.log'
    r=timed(['bash','programs/sglp/cva/run.sh',f'cascade/{cas}/platform.glp',printed,'census',until,str(seed),log],tree,stem+'.out')
    text=open(stem+'.out').read()
    if r['exit']: sys.exit(f'compare.py: the run {stem} failed:\n{text[-3000:]}')
    for k in ('reductions','tries','messages'):
        r[k]=number(k,text)
        if r[k] is None: sys.exit(f'compare.py: run.sh printed no {k}: {stem}.out')
    return r

def med(xs): xs=[x for x in xs if x is not None]; return statistics.median(xs) if xs else None

def main():
    a=sys.argv[1:]
    if a and a[0]=='--acts':
        for f in a[1:]:
            r=acts(f); w=sum(r['waits'].values(),[])
            print(f"{f}: taken {sum(r['taken'].values())} {r['taken']}, refused {sum(r['refused'].values())} {r['refused']}, open {r['open']}, wait median {med(w)}, mean {sum(w)/len(w) if w else None}")
        return 0
    reps=3; only=list(CASES); check=True; pos=[]
    while a:
        x=a.pop(0)
        if x=='--reps' and a: reps=int(a.pop(0))
        elif x=='--only' and a: only=a.pop(0).split(',')
        elif x=='--skip-check': check=False
        else: pos.append(x)
    if len(pos) not in (2,3) or reps<1 or any(c not in CASES for c in only) or any(x.startswith('-') for x in pos):
        print(__doc__,file=sys.stderr); return 2
    out=os.path.abspath(pos[0]); trees=dict(zip(('before','after'),map(os.path.abspath,pos[1:])))
    if os.path.exists(out): sys.exit(f'compare.py: {out} exists')
    os.makedirs(out)
    res={'date':time.strftime('%Y-%m-%d %H:%M UTC',time.gmtime()),'reps':reps,'trees':{},'runs':[],'cascade':[]}
    cpu=next((l.split(':',1)[1].strip() for l in open('/proc/cpuinfo') if l.startswith('model name')),platform.processor()) if os.path.exists('/proc/cpuinfo') else shell(['sysctl','-n','machdep.cpu.brand_string'],'/').strip()
    res['machine']={'processor':cpu,'cores':os.cpu_count(),'system':platform.system(),'dart':shell(['dart','--version'],'/').strip()}
    for n,t in trees.items():
        subprocess.run(['bin/glpc'],cwd=f'{t}/glp_runtime',input=':quit\n',text=True,stdout=subprocess.DEVNULL,stderr=subprocess.DEVNULL,check=True) # builds the REPL
        res['trees'][n]={'commit':shell(['git','rev-parse','HEAD'],t).strip(),
          'changed':shell(['git','status','--porcelain','--untracked-files=no'],t).split('\n')[:-1],
          'sizes':{c:{f:os.path.getsize(f'{t}/cascade/{CASES[c][0]}/{f}') for f in ('platform.vglp','platform.glp')} for c in only}}
    def save(): json.dump(res,open(out+'/results.json','w'),indent=1)
    def cascade(c,rep):
        for n,t in trees.items():
            r=timed(['bash','cascade.sh',c,'--check'],t,f'{out}/cascade_{c}_{n}_{rep}.out')
            if r['exit']: sys.exit(f'compare.py: cascade.sh {c} --check fails in {t}: {out}/cascade_{c}_{n}_{rep}.out')
            res['cascade'].append(dict(r,tree=n,contract=c,rep=rep)); save()
    # The first of the cascade's runs is its check of every contract, before any run over a platform.
    if check:
        for c in CASCADE+CASCADE_ONCE: cascade(c,1)
        for rep in range(2,reps+1):
            for c in CASCADE: cascade(c,rep)
    printed={}
    for n,t in trees.items():
        for c in only:
            cas,rec,src,_=CASES[c]; d=f'{out}/printed_{c}_{n}'; os.makedirs(d); printed[n,c]=d
            shell(['bash','programs/sglp/transform.sh','--interface',f'cascade/{cas}/interface.glp','--source',f'{rec}/{src}','--out',d],t)
    for rep in range(1,reps+1):
        for c in only:
            for seed in SEEDS:
                for kind,until in (('load','1 second'),('run',CASES[c][3])):
                    for n,t in trees.items():
                        stem=f'{out}/{c}_{seed}_{kind}_{n}_{rep}'
                        r=sglp_run(t,c,printed[n,c],seed,until,stem)
                        r.update(tree=n,case=c,seed=seed,kind=kind,rep=rep)
                        if kind=='run':
                            x=acts(stem+'.log'); r.update(taken=x['taken'],refused=x['refused'],open=x['open'],waits={k:med(v) for k,v in x['waits'].items() if any(v)},wait_mean=sum(map(sum,x['waits'].values()))/(sum(x['taken'].values()) or 1))
                            first=f'{out}/{c}_{seed}_run_{n}_1.log'
                            if not filecmp.cmp(first,stem+'.log',False): sys.exit(f'compare.py: two runs of one tree and one seed give two logs: {first}, {stem}.log')
                        res['runs'].append(r); save()
    summary(res,out,only,list(trees)); print(open(out+'/summary.md').read()); return 0

def fmt(x): return '---' if x is None else f'{x:,.0f}' if abs(x)>=1000 else f'{x:.4g}'

def table(rows,trees,one='Value'):
    """The lines of a table of the measures rows, each a name and a function of a copy, with the change where the copies are two."""
    two=len(trees)==2
    L=['| Measure | '+('Before | After | Change |' if two else f'{one} |'),'|---|'+'---|'*(3 if two else 1)]
    for name,f in rows:
        vs=[f(n) for n in trees]
        ch=[] if not two else ['---' if None in vs else 'none' if vs[0]==vs[1] else 'from 0' if not vs[0] else f'{100*(vs[1]-vs[0])/vs[0]:+.1f} %']
        L.append(f'| {name} | '+' | '.join([fmt(v) for v in vs]+ch)+' |')
    return L+['']

def summary(res,out,only,trees):
    def pick(n,c,s,kind,k): return med([r.get(k) for r in res['runs'] if (r['tree'],r['case'],r['seed'],r['kind'])==(n,c,s,kind)])
    m=res['machine']
    L=['# The performance of the compiler of contracts to vGLP','',f"Made by tools/cloud/bench/compiler/compare.py on {res['date']}, {res['reps']} repetitions, the median of them.",'',
       f"The machine: {m['processor']}, {m['cores']} cores, {m['system']}; {m['dart']}.",'']
    for n in trees:
        t=res['trees'][n]; L.append(f"- {n}: GLP {t['commit']}"+(f", with {len(t['changed'])} files changed" if t['changed'] else ''))
    L+=['','Per act taken is the run less its load, over the acts taken.','']
    for c in only:
        for s in SEEDS:
            L+=[f'## {c}, until {CASES[c][3]}, seed {s}','']
            def one(n): return next(r for r in res['runs'] if (r['tree'],r['case'],r['seed'],r['kind'])==(n,c,s,'run'))
            def total(n,k): return sum(one(n)[k].values())
            def per(n,k):
                x,l,t=pick(n,c,s,'run',k),pick(n,c,s,'load',k),total(n,'taken')
                return None if x is None or l is None or not t else (x-l)/t
            rows=[('Wall seconds for each act taken',lambda n:per(n,'wall')),('User seconds for each act taken',lambda n:per(n,'user')),
              ('Reductions for each act taken',lambda n:per(n,'reductions')),('Messages for each act taken',lambda n:per(n,'messages')),
              ('Simulated seconds from request to act, the mean of all acts',lambda n:pick(n,c,s,'run','wait_mean')),
              *[(f'Simulated seconds from request to act, the median of {k}',lambda n,k=k:one(n)['waits'].get(k,0)) for k in sorted({k for n in trees for k in one(n)['waits']})],
              ('Load, wall seconds',lambda n:pick(n,c,s,'load','wall')),('Load, user seconds',lambda n:pick(n,c,s,'load','user')),
              ('Run, wall seconds',lambda n:pick(n,c,s,'run','wall')),('Run, user seconds',lambda n:pick(n,c,s,'run','user')),
              ('Reductions',lambda n:pick(n,c,s,'run','reductions')),('Messages',lambda n:pick(n,c,s,'run','messages')),('Tries',lambda n:pick(n,c,s,'run','tries')),
              ('Acts taken',lambda n:total(n,'taken')),('Acts refused',lambda n:total(n,'refused')),('Requests open at the end',lambda n:pick(n,c,s,'run','open')),
              ('Largest memory, MB',lambda n:pick(n,c,s,'run','mb'))]
            L+=table(rows,trees,'Median')
            if len(trees)==2:
                same=filecmp.cmp(f'{out}/{c}_{s}_run_before_1.log',f'{out}/{c}_{s}_run_after_1.log',False)
                L+=['The logs of the two copies are '+('the same.' if same else 'not the same.'),'']
    L+=['## The size of the platforms, in bytes','']+table([(f'{c}, {f}',lambda n,c=c,f=f:res['trees'][n]['sizes'][c][f]) for c in only for f in ('platform.vglp','platform.glp')],trees)
    if res['cascade']:
        cs=list(dict.fromkeys(r['contract'] for r in res['cascade']))
        L+=['## The cascade, cascade.sh --check','']+table([(f'{c}, {k} seconds',lambda n,c=c,k=k:med([r[k] for r in res['cascade'] if (r['contract'],r['tree'])==(c,n)])) for c in cs for k in ('wall','user')],trees,'Median')
        L+=['The contracts run once: '+', '.join(CASCADE_ONCE)+'.','']
    open(out+'/summary.md','w').write('\n'.join(L))

if __name__=='__main__': sys.exit(main())
