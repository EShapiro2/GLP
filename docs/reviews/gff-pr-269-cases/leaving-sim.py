"""leaving-sim.py --- followers who leave: gff_mesh of GLP pull request 270 on the record of a Mesh Feeds, for each record given.

    python3 leaving-sim.py GFF_MESH OUTDIR NAME=RECORD ...     RECORD: the directory Mesh-Feeds of the record

The present gff_mesh does not read an atom of five arguments (contract.rs:317), and has no introduction: take linked_kept
and parted_kept out of full-schemas.txt, and knows(Alice,Dave) out of Follow.  GFF T11, 2026-12-29."""
import subprocess,json,os,sys,glob,collections
from concurrent.futures import ThreadPoolExecutor
B,O=sys.argv[1:3]
R=dict(a.split('=',1) for a in sys.argv[3:])
F={'ws':'--family ws --n 10000 --k 6 --beta 0.1 --pmille 308','grid':'--family grid --rows 100 --cols 100 --pmille 520','kl':'--family kleinberg --rows 100 --cols 100 --q 1 --exponent 2 --pmille 450','exp':'--family expander --n 10000 --d 6 --pmille 300','ba':'--family ba --n 10000 --m 3 --pmille 250'}
os.makedirs(O,exist_ok=True)
def one(j):
    v,fam,cap,g=j; out=f'{O}/{v}-{fam}-{cap}-{g}.json'
    if os.path.exists(out): return
    c=[B,'--record',R[v],*F[fam].split(),'--gseed',str(g),'--seed','1','--days','30','--items','1','--removal-trials','1','--snapshot-trials','1','--churn','graceful','--turnover','3','--marks',','.join(str(i/10) for i in range(31)),'--cap',str(cap),'--json',out]
    r=subprocess.run(c,capture_output=True,text=True,timeout=200)
    if r.returncode: print(j,r.stderr[-200:])
jobs=[(v,f,c,g) for f,c,gs in [('ws',100,range(100,260)),('ws',1000,range(100,130)),('grid',100,range(100,140)),('kl',100,range(100,140)),('exp',100,range(100,140)),('ba',100,range(100,140)),('grid',1000,range(100,110)),('kl',1000,range(100,110)),('exp',1000,range(100,110)),('ba',1000,range(100,110))] for g in gs for v in R]
with ThreadPoolExecutor(4) as ex: list(ex.map(one,jobs))

D=collections.defaultdict(lambda:[0]*7)
for f in glob.glob(O+'/*.json'):
    v,fam,cap,g=os.path.basename(f)[:-5].split('-'); c=json.load(open(f))['churn']
    S=[x for t,x in sorted(c['snapshots'].items(),key=lambda q:float(q[0]))]
    if c['initial_members']<50 or S[0]['connected']<1: continue      # small audiences, and a follower with no way at the start
    d=D[(cap,fam,v)]; worst=0
    for x in S[1:]:
        cut=round((1-x['connected'])*x['members']); no=round(x['no_live_link']*x['members'])
        d[2]+=cut-no; d[3]+=no; worst=max(worst,cut-no)
    d[0]+=1; d[1]+=worst>0; d[4]=max(d[4],worst); d[5]+=S[-1]['leavers_still_linked']; d[6]+=sum(x['live_links_mean'] for x in S[1:])/len(S[1:])
print('audience graph clause | runs | runs in which followers with a link are cut off | most of them at once | leavers still linked at the end | links of a follower')
for k in sorted(D):
    d=D[k]; print('|',' | '.join(map(str,(*k,d[0],d[1],d[4],round(d[5]/d[0]),round(d[6]/d[0],2)))),'|')
