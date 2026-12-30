#!/usr/bin/env python3
"""cands.py CONTRACT N -- how many of the reductions of the act N of the course find the candidates of a volition: each call of cands_of/2 and ways_of/2 in the trace, and the reductions of one such call by itself."""
import sys,subprocess,re,collections,os
sys.path.insert(0,'/root/perf/bin'); import course
c,N=sys.argv[1],int(sys.argv[2]); k=course.course(c); T=f'/home/user/wt/new/programs/vglp/cva/tmp.perf/b_{c}'; X=T.replace('/b_','/b_x'); os.makedirs(X,exist_ok=True)
s=open(T+'/self.glp').read()+'\nexported procedure cost_c(Vol?).\ncost_c(I) :- cands_of(I?, _).\nexported procedure cost_w(Vol?).\ncost_w(I) :- ways_of(I?, _).\n'; open(X+'/self.glp','w').write(s)
for f in os.listdir(T):
    if f!='self.glp': open(f'{X}/{f}','w').write(open(f'{T}/{f}').read())
def calls(n):
    C=collections.Counter()
    P=subprocess.Popen(['/root/perf/bin/go.sh','new',c,':trace',k.goals(n)[1]],stdout=subprocess.PIPE,text=True,errors='replace')
    for l in P.stdout:
        m=re.match(r'[^(]*:(cands_of|ways_of)\((vol\(.*?\)), X\d+\) :- ',l) if ' :- ' in l else None
        if m: C[m[1],m[2]]+=1
    return C
from concurrent.futures import ThreadPoolExecutor
with ThreadPoolExecutor(2) as e: a,b=e.map(calls,(N-1,N))
d=b-a; L=list(d); o=subprocess.run(['/root/perf/bin/go.sh','new','x'+c]+[f"cost_{x[0][0]}({x[1]})." for x in L],capture_output=True,text=True).stdout
r=[int(x) for x in re.findall(r'^reductions (\d+)',o,re.M)]; assert len(r)==len(L),(len(r),len(L),o[-600:])
print(c,k.lab[N-1],'calls',sum(d.values()),'different',len(L),'reductions in them',sum(d[x]*y for x,y in zip(L,r)),'if each once',sum(r))
for x,y in sorted(zip(L,r),key=lambda z:-d[z[0]]*z[1])[:4]: print('  ',d[x],'x',y,x[0],x[1][:130])
