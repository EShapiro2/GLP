#!/usr/bin/env python3
"""peract.py CONTRACT -- reductions and messages of each act: the run of the first N acts less the run of the first N-1, both sides."""
import sys,subprocess,re,json
sys.path.insert(0,'/root/perf/bin'); import course
from concurrent.futures import ThreadPoolExecutor
c=sys.argv[1]; k=course.course(c); N=len(k.lab)
def run(side):
    gs=[k.goals(n)[side=='new'] for n in range(N+1)]
    o=subprocess.run(['/root/perf/bin/go.sh',side,c]+gs,capture_output=True,text=True).stdout
    r=[int(x) for x in re.findall(r'^reductions (\d+)',o,re.M)]; m=[int(x) for x in re.findall(r'messages\((\d+)\)',o)]
    assert len(r)==len(m)==N+1,(side,len(r),len(m),N+1); return r,m
with ThreadPoolExecutor(2) as e: res=dict(zip(('old','new'),e.map(run,('old','new'))))
rows=[(k.lab[i],*(res[s][j][i+1]-res[s][j][i] for s in ('old','new') for j in (0,1))) for i in range(N)]
json.dump({'rows':rows,'total':{s:(res[s][0][-1],res[s][1][-1]) for s in res}},open(f'/root/perf/out/peract{__import__('os').environ.get('TAG','')}_{c}.json','w'))
print(f'== {c}'); print(f'{"act":28}{"old red":>9}{"new red":>9}{"old msg":>9}{"new msg":>9}')
for l,a,b,x,y in rows: print(f'{l:28}{a:9}{x:9}{b:9}{y:9}')
print('total',{s:(res[s][0][-1],res[s][1][-1]) for s in res})
