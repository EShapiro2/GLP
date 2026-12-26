#!/usr/bin/env python3
"""cycle.py --- one cycle of the test of a change of the compiler of contracts to vGLP, in less than
10 minutes (Udi, 2026-12-26 20:58 and 21:32 UTC; IVMAT T2 wrote it, sGLP T17 reviewed it,
IVMAT_inbox 21:33 UTC).

  python3 -I tools/cloud/bench/compiler/cycle.py <out> <before> [<after>] [--stage]

<before> and <after> are the roots of two copies of GLP, each with its own compiler, runtime and
records of the cascade, a change of the compiler with the records it prints; with <before> alone the
results are a baseline.  Run it on 4 cores with no other work.  <out> is a new directory:
summary.md, results.json, and each run's log and output.

1. cascade.sh <contract> --check in each copy, two contracts at a time.  Where one fails its
   platform is not what the compiler prints: the cycle stops.
2. Of each benchmark, transform.sh prints the owner's population over the copy's own interface.glp,
   and replay.py puts in it the persons of courses/<benchmark>.log, the requests and the answers of
   the run of seed 4 on GLP a020cff6e.  So both copies get the same course.
3. Of each benchmark, a load, the run until 0.001 second, and the run of the whole course, two
   benchmarks at a time.

The copies run side by side, so the work of the machine is the same for both.  Where the two copies
do not take and refuse the same acts, the summary says so, and the numbers for each act are then not
of the same work.

No bond is due in the first day of Bonds, which is the horizon of a cycle.  --stage, at the end of a
stage, runs Bonds for its 2 days, and the cascade of Community Market besides, which takes about 10
minutes."""
import json,os,sys,time
from concurrent.futures import ThreadPoolExecutor

HERE=os.path.dirname(os.path.abspath(__file__)); sys.path.insert(0,HERE)
import compare,replay

SEED=4
CASES={ # name: (horizon in seconds, when an approval is answered)
 'Friendship':(21600,'in-order'),'Bonds':(86400,'at-once'),'Denominated-Coins':(900,'at-once'),'Coins':(180,'at-once')}
CASCADE=('children','friendship','coins','groups','bonds','denominated_coins')

def main():
    a=sys.argv[1:]; stage='--stage' in a; a=[x for x in a if x!='--stage']
    if len(a) not in (2,3) or any(x.startswith('-') for x in a): print(__doc__,file=sys.stderr); return 2
    out=os.path.abspath(a[0]); trees=dict(zip(('before','after'),map(os.path.abspath,a[1:])))
    if os.path.exists(out): sys.exit(f'cycle.py: {out} exists')
    os.makedirs(out); begin=time.monotonic()
    cases=dict(CASES,Bonds=(172800,'at-once')) if stage else CASES
    contracts=CASCADE+(('community_market',) if stage else ())
    res={'date':time.strftime('%Y-%m-%d %H:%M UTC',time.gmtime()),'stage':stage,'trees':{},'cascade':{},'runs':{}}
    def both(f):
        """f of each copy, side by side."""
        with ThreadPoolExecutor(2) as e: return dict(zip(trees,e.map(f,trees)))
    def two(f,xs):
        """f of each of xs, two at a time."""
        with ThreadPoolExecutor(2) as e: return dict(zip(xs,e.map(f,xs)))
    def built(n):
        compare.shell(['bash','-c','echo :quit | bin/glpc'],f'{trees[n]}/glp_runtime')
        return {'commit':compare.shell(['git','rev-parse','HEAD'],trees[n]).strip(),
          'changed':compare.shell(['git','status','--porcelain','--untracked-files=no'],trees[n]).split('\n')[:-1]}
    res['trees']=both(built)
    def cascade(c): return both(lambda n:compare.timed(['bash','cascade.sh',c,'--check'],trees[n],f'{out}/cascade_{c}_{n}.out'))
    res['cascade']=two(cascade,contracts)
    failed=[f'{out}/cascade_{c}_{n}.out' for c,r in res['cascade'].items() for n in trees if r[n]['exit']]
    if failed: sys.exit('cycle.py: cascade.sh --check fails: '+', '.join(failed))
    def run(c):
        cas,rec,src,_=compare.CASES[c]; horizon,answered=cases[c]
        def one(n):
            t=trees[n]; printed,repeated=f'{out}/printed_{c}_{n}',f'{out}/course_{c}_{n}'; os.makedirs(printed)
            compare.shell(['bash','programs/sglp/transform.sh','--interface',f'cascade/{cas}/interface.glp','--source',f'{rec}/{src}','--out',printed],t)
            events=replay.population(f'{HERE}/courses/{c}.log',f'{t}/cascade/{cas}/interface.glp',printed,repeated,horizon,answered=='in-order')
            load=compare.sglp_run(t,c,repeated,SEED,'0.001 second',f'{out}/{c}_load_{n}')
            r=compare.sglp_run(t,c,repeated,SEED,'1000 years',f'{out}/{c}_run_{n}')
            return dict(r,load=load,events=events,**compare.acts(f'{out}/{c}_run_{n}.log'))
        return both(one)
    res['runs']=two(run,list(cases))
    res['seconds']=round(time.monotonic()-begin)
    json.dump(res,open(f'{out}/results.json','w'),indent=1)
    text=summary(res,list(trees)); open(f'{out}/summary.md','w').write(text); print(text); return 0

def summary(res,trees):
    L=['# A cycle of the compiler of contracts to vGLP','',
       f"Made by tools/cloud/bench/compiler/cycle.py{' --stage' if res['stage'] else ''} on {res['date']}, in {res['seconds']} seconds.",'']
    for n in trees:
        t=res['trees'][n]; L.append(f"- {n}: GLP {t['commit']}"+(f", with {len(t['changed'])} files changed" if t['changed'] else ''))
    L+=['','For each act taken is the run less its load, over the acts taken.  The simulated seconds are from the event of a request to its act, the mean of the acts taken.','']
    for c,r in res['runs'].items():
        def total(n,k): return sum(r[n][k].values())
        def per(k): return lambda n:(r[n][k]-r[n]['load'][k])/(total(n,'taken') or 1)
        L+=[f'## {c}','']+compare.table([('Wall seconds for each act taken',per('wall')),('User seconds for each act taken',per('user')),
          ('Reductions for each act taken',per('reductions')),('Messages for each act taken',per('messages')),
          ('Simulated seconds from request to act',lambda n:sum(map(sum,r[n]['waits'].values()))/(total(n,'taken') or 1)),
          ('Load, wall seconds',lambda n:r[n]['load']['wall']),('Run, wall seconds',lambda n:r[n]['wall']),
          ('Reductions',lambda n:r[n]['reductions']),('Messages',lambda n:r[n]['messages']),
          *[(f'{k.capitalize()}: {x}',lambda n,k=k,x=x:r[n][k].get(x,0)) for k in ('taken','refused') for x in sorted({x for n in trees for x in r[n][k]})],
          ('Acts taken',lambda n:total(n,'taken')),('Acts refused',lambda n:total(n,'refused')),
          ('Requests open at the end',lambda n:r[n]['open']),('Requests that no question took',lambda n:r[n]['unasked']),
          ('Largest memory, MB',lambda n:r[n]['mb'])],trees)
        if len(trees)==2:
            same=all(r['before'][k]==r['after'][k] for k in ('taken','refused'))
            L+=['The two copies take and refuse the same acts.' if same else '**The two copies do not take and refuse the same acts, so the numbers for each act are not of the same work.**','']
    L+=['## The cascade, cascade.sh --check','']+compare.table([(f'{c}, wall seconds',lambda n,r=r:r[n]['wall']) for c,r in res['cascade'].items()],trees)
    return '\n'.join(L)

if __name__=='__main__': sys.exit(main())
