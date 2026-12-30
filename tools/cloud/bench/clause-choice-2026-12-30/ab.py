import sys,subprocess,tempfile,json,statistics as st
sys.path.insert(0,'/home/user/GLP-opt/tools/cloud/bench')
import run_cases as R
reps=int(sys.argv[1]); trees=sys.argv[2].split(','); names=sys.argv[3:]
trees=['/home/user/GLP-'+t for t in trees]
exes=[R.build(t) for t in trees]
for c in R.select(names):
    for t in trees:
        import os
        if c.get("platform") and not os.path.isdir(f"{t}/programs/{c['load'][0]}"): R.platforms.write(t,c["name"])
tmp=tempfile.mkdtemp()
for c in R.select(names):
    v=[[] for _ in trees]; cnt=[None]*len(trees)
    for i in range(reps):
        cp=['0,1','2,3']; cp=cp if i%2==0 else cp[::-1]
        ps=[subprocess.Popen(['taskset','-c',q]+R.command(e,t,c,tmp),cwd=t+'/glp_runtime',stdout=open(f'{tmp}/o{q[0]}','w+'),stderr=subprocess.DEVNULL,text=True) for q,e,t in zip(cp,exes,trees)]
        for k,p in enumerate(ps):
            p.wait(); o=open(f'{tmp}/o{cp[k][0]}').read(); j=json.loads([l for l in o.splitlines() if l.startswith('{"load_ms"')][-1])
            v[k].append(j['run_ms']); cnt[k]=(j['reductions'],j['tries'],j['cells'],j['status'])
    m=[st.mean(x) for x in v]
    print(f"{c['name']:12s}",*[f"{x:7.0f}" for x in m],*[f"{100*(x/m[0]-1):+6.1f}%" for x in m[1:]],'' if len(set(cnt))==1 else cnt,flush=True)
