"""table.py: the table of REPORT.md, main against the branch.  python3 -I table.py <directory>"""
import json,sys,statistics as st
geo=1;n=0;tot=[0,0]
for g in ('classic','real','platform'):
    d=json.load(open(f'{sys.argv[1]}/{g}.json')); by={}
    for e in d: by.setdefault(e['case'],[]).append(e['runs'])
    for c,(a,b) in by.items():
        m=[st.median(x['run_ms'] for x in r)/1000 for r in (a,b)]; mem=[[x['max_rss_mb'] for x in r] for r in (a,b)]
        rg=lambda r:f"{min(x['run_ms'] for x in r)/1000:.2f}–{max(x['run_ms'] for x in r)/1000:.2f}"
        geo*=m[1]/m[0];n+=1;tot[0]+=m[0];tot[1]+=m[1]
        print(f"| {c} | {m[0]:.2f} | {m[1]:.2f} | −{100*(1-m[1]/m[0]):.0f}% | {rg(a)} | {rg(b)} | {st.median(mem[0]):.0f} | {st.median(mem[1]):.0f} | {min(mem[0]):.0f}–{max(mem[0]):.0f} | {min(mem[1]):.0f}–{max(mem[1]):.0f} |")
print('geo',100*(geo**(1/n)-1),'sum',tot,100*(tot[1]/tot[0]-1),file=sys.stderr)
