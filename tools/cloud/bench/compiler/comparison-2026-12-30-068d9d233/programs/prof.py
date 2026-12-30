#!/usr/bin/env python3
"""prof.py new|old CONTRACT N -- which procedures take the reductions of the act N of the course, from the REPL's trace; the act's label, the total, the first of the list."""
import sys,subprocess,re,collections
sys.path.insert(0,'/root/perf/bin'); import course
s,c,N=sys.argv[1],sys.argv[2],int(sys.argv[3]); k=course.course(c); 
def cnt(n):
    P=subprocess.Popen(['/root/perf/bin/go.sh',s,c,':trace',k.goals(n)[s=='new']],stdout=subprocess.PIPE,text=True,errors='replace'); C=collections.Counter(); ex=[]
    for l in P.stdout:
        m=re.match(r'(?:GLP> )?(?:[^(:]*:)?([a-z_][A-Za-z_0-9]*)\(',l) if ' :- ' in l else None
        if m: C[m[1]]+=1
        if len(ex)<3 and 'GLP' not in l: ex.append(l[:150])
    return C,ex
a,_=cnt(N-1); b,ex=cnt(N); d=b-a
print(s,c,k.lab[N-1],sum(d.values())); print(', '.join(f'{x} {n}' for x,n in d.most_common(26))); 
if '-v' in sys.argv: print(ex)
