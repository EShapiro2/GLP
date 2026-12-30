"""table.py: the table of REPORT.md, from the runs.  python3 -I table.py <directory>"""
import json,statistics as st,sys
D=sys.argv[1]  # the directory of classic.json, real.json, platform.json
steps=['GLP-base','GLP-s1','GLP-s2','GLP-s3','GLP']
rows=[];tot={t:0 for t in steps}
geo={t:1.0 for t in steps};n=0
same=True
for g in ('classic','real','platform'):
    try:d=json.load(open(f'{D}/{g}.json'))
    except FileNotFoundError: continue
    by={}
    for e in d: by.setdefault(e['case'],{})[e['tree'].split('/')[-1]]=e['runs']
    for c,t in by.items():
        m={k:st.median(x['run_ms'] for x in r)/1000 for k,r in t.items()}
        cpu={k:st.median(x['run_cpu_ms'] for x in r)/1000 for k,r in t.items()}
        mem={k:st.median(x['max_rss_mb'] for x in r) for k,r in t.items()}
        lo={k:(min(x['run_ms'] for x in r)/1000,max(x['run_ms'] for x in r)/1000) for k,r in t.items()}
        sig={(x['reductions'],x['tries'],x['cells'],x['status'],x['goals_left']) for r in t.values() for x in r}
        same&=len(sig)==1
        b=m['GLP-base'];ks=[k for k in steps if k in m]
        n+=1
        for k in ks: geo[k]*=m[k]/b; tot[k]+=m[k]
        print(f"| {c} | {b:.2f} | "+" | ".join(f"{100*(m[k]/b-1):+.0f}%".replace('-','−') for k in ks[1:])+f" | {m[ks[-1]]:.2f} | {lo[ks[0]][0]:.2f}–{lo[ks[0]][1]:.2f} | {lo[ks[-1]][0]:.2f}–{lo[ks[-1]][1]:.2f} | {100*(cpu[ks[-1]]/cpu[ks[0]]-1):+.0f}% | {mem[ks[0]]:.0f} | {mem[ks[-1]]:.0f} |")
print('same work everywhere',same,'n',n)
print('geomean',{k:round(100*(v**(1/n)-1),1) for k,v in geo.items()}); print('sum',{k:(round(v,1),round(100*(v/tot['GLP-base']-1),1)) for k,v in tot.items() if v})
