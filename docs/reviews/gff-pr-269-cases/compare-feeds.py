"""Compare the eight boxes of clauses and the five boxes of schemas of Feeds, its extensions and its parents with GLP.
Usage: python3 -I compare-feeds.py PAPER GLP"""
import re,glob,sys
P=sys.argv[1]+'/sections/'; G=sys.argv[2]+'/'
def plain(t):
    lab={}
    t=re.sub(r'\\artlabel\{[^}]*\}|\\label\{[^}]*\}','',t)
    for f in glob.glob(P+'*.tex'):
        for env in re.findall(r'\\begin\{enumerate\}.*?\\end\{enumerate\}',open(f).read(),re.S):
            for i,it in enumerate(re.split(r'\\item(?!\w)',env)[1:],1):
                for l in re.findall(r'label\{cl:([^}]*)\}',it): lab[l]=i
    t=re.sub(r'\\cl\{([^}]*)\}\{([^}]*)\}',lambda m:f"{m[1]}:{lab.get(m[1]+'-'+m[2],'?')}",t)
    t=re.sub(r'\\cl\{([^}]*)\}\{([^}]*)\}',r'\1',t)
    t=re.sub(r'~?\\cite\{[^}]*\}| \(GRH, [^)]*\)','',t)
    t=re.sub(r'\\(emph|texttt)\{([^{}]*(?:\{\}[^{}]*)*)\}',r'\2',t)
    for a,b in ((r'\textless{}','<'),(r'\textgreater{}','>'),(r'\enf~','■ '),(r'\und~','○ '),(r'\att~','◆ '),(r'\par',''),('$',''),('*','')): t=t.replace(a,b)
    return re.sub(r'\s+',' ',t).strip()
C=[('gkk','programs/gsc/Knowledge'),('gsg','programs/gsc/Friendship'),('gdo','programs/lbm/Overlay'),('gdo-l','programs/gff/Labelled-Overlay'),('gff','programs/gff/Feeds'),('gff-ps','programs/gff/Short-Feeds'),('gff-fr','programs/gff/Resilient-Feeds'),('gff-fr-bc','programs/gff/Backchannel-Feeds')]
for k,f in C:
    s=open(P+f'artefact-clauses-{k}.tex').read()
    s=re.sub(r'\\begin\{contractbox\}.*|\\end\{contractbox\}|\\begin\{enumerate\}\[.*?\]\n|\\end\{enumerate\}|\\smallskip','',s)
    out=[];n=0
    for l in s.splitlines():
        if not l.strip() or l.startswith('%'): continue
        if l.startswith(r'\item'): n+=1; l=f'{n}. '+l[5:]
        if l.startswith(r'\pragmas'): l='Interface pragmas'
        out.append(plain(l))
    t=[plain(l) for l in open(G+f+'.txt') if not l.startswith('%') and l.strip()]
    i=t.index('Logic pragmas'); j=t.index('Interface pragmas') if 'Interface pragmas' in t else len(t)
    ref=t[1:i]; ip=t[j:]
    ref+=ip if len(ip)>1 else []
    print(k,'EQUAL' if out==ref else 'DIFF')
    for a in out:
        if a not in ref: print('   paper only:',a)
    for a in ref:
        if a not in out: print('   GLP only  :',a)
def tx(t):
    t=re.sub(r'\\math(?:it|rm)\{([^}]*)\}',r'\1',t)
    for a,b in (('\\_','_'),('\\neg','~'),('{<}','<'),('$',''),('~ ','~')): t=t.replace(a,b)
    return re.sub(r'\bx\b','Item',re.sub(r'\bd\b','D',t))
atoms=lambda t: sorted(re.findall(r'~?\w+\([^)]*\)',t))
R={'gdo-l':'Labelled-Overlay','gff':'Feeds','gff-ps':'Short-Feeds','gff-fr':'Resilient-Feeds','gff-fr-bc':'Backchannel-Feeds'}
for k,f in R.items():
    s=tx(open(P+f'artefact-schemas-{k}.tex').read().replace('guarded~by~','guarded by '))
    paper=[];h=None
    for l in s.splitlines():
        if '\\leftarrow' in l and '\\sasbody' not in l: h=l
        m=re.search(r'\\sasbody\{(.*)\}',l)
        if m: paper.append((atoms(h),atoms(m[1]),re.findall(r'\w+',m[1].split('guarded by')[1]) if 'guarded by' in m[1] else []))
    rec=[]
    for l in open(G+f'cascade/{f}/full-schemas.txt'):
        if '<-' not in l: continue
        a,b=l.split('<-',1); b=b.split(' possibly ')[0]
        g=re.findall(r'\w+',b.split('guarded by')[1]) if 'guarded by' in b else []
        rec.append((l.split(':')[0],atoms(a),[x for x in atoms(b) if not re.match(r'(person|identity)\(',x)],g,l))
    print(k,len(paper),'schemas in the paper')
    for p in paper:
        if not any((a,b,g)==p for _,a,b,g,_ in rec): print('   not in GLP:',p)
