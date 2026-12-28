"""Compare the clauses and the schemas of Mesh Feeds in the GFF paper with the contracts.

Usage: python3 -I compare.py PAPER GLP RECORD
PAPER   a clone of GFF-Grassroots-Feeds-and-Followers
GLP     a checkout of GLP that has programs/gff/Mesh-*.txt
RECORD  the directory that programs/gff/cascade-drafts.sh wrote; it holds Mesh-Feeds/full-schemas.txt
It prints each line that only one side has, and "ok" or "DIFF" for each schema.
"""
import re,glob,sys
if len(sys.argv)!=4: sys.exit(__doc__)
P=sys.argv[1]+'/sections/'; W=sys.argv[2]+'/programs/gff/'
# clauses
def plain(t):
    t=re.sub(r'\\artlabel\{[^}]*\}','',t)
    lab={}
    for f in glob.glob(P+'*.tex'):
        s=open(f).read()
        for env in re.findall(r'\\begin\{enumerate\}.*?\\end\{enumerate\}',s,re.S):
            for i,it in enumerate(re.split(r'\\item(?!\w)',env)[1:],1):
                for l in re.findall(r'label\{cl:([^}]*)\}',it): lab[l]=i
    t=re.sub(r'\\cl\{([^}]*)\}\{([^}]*)\}',lambda m:f"{m[1]}:{lab.get(m[1]+'-'+m[2],'?')}",t)
    t=re.sub(r'\\(emph|texttt)\{([^{}]*(?:\{\}[^{}]*)*)\}',r'\2',t)
    t=t.replace('\\textless{}','<').replace('\\textgreater{}','>').replace('\\enf~','■ ').replace('\\par','')
    return re.sub(r'\s+',' ',t).strip()
for n in 'Following Links Settling Leaving Delivery Feeds'.split():
    s=open(P+f'artefact-clauses-mesh-{n.lower()}.tex').read()
    s=re.sub(r'\\begin\{contractbox\}\{[^}]*\}|\\end\{contractbox\}|\\begin\{enumerate\}\[.*?\]\n|\\end\{enumerate\}','',s,flags=re.S)
    out=[];k=0
    for l in s.splitlines():
        if not l.strip():continue
        if l.startswith('\\item'): k+=1; l=f'{k}. '+l[5:]
        if l.startswith('\\pragmas'): l='Interface pragmas'
        out.append(plain(l))
    t=[l.replace('*','').strip() for l in open(W+f'Mesh-{n}.txt') if not l.startswith('%') and l.strip()]
    i=t.index('Logic pragmas'); j=t.index('Interface pragmas')
    ref=t[1:i]+(t[j:] if len(t)>j+1 else [])
    ref=[re.sub(r'\s+',' ',x) for x in ref]
    print(n,'lines',len(out),len(ref),'EQUAL' if out==ref else '')
    for a in out:
        if a not in ref: print('   paper only:',a)
    for a in ref:
        if a not in out: print('   file only :',a)
# schemas
def atoms(t): return sorted(re.findall(r'~?\w+\([^)]*\)',t))
def tx(t):
    t=re.sub(r'\\math(?:it|rm)\{([^}]*)\}',r'\1',t).replace('\\_','_').replace('\\neg','~').replace('{<}','<').replace('{\\ge}','>=').replace('$','')
    t=t.replace('~ ','~')
    return re.sub(r'\b(x)\b','Item',re.sub(r'\bn\b','Hop',t))
s=tx(open(P+'artefact-schemas-mesh.tex').read()); s=s.replace('guarded~by~','guarded by ')
paper=[];con=None;num=None
for l in s.splitlines():
    m=re.match(r'\\boxsub\{(.*)\}',l)
    if m: con=m[1]
    m=re.match(r'\\item\[(\d+)\.\] (.*)',l)
    if m: num=int(m[1]);head=m[2]
    m=re.match(r'\\sashead\{(.*)\}',l)
    if m: head=m[1]
    m=re.match(r'\\sasbody\{(.*)\}',l)
    if m: b=m[1]; g=re.search(r'guarded by (\w+)',b); paper.append((con,num,atoms(head),atoms(b),g and g[1]))
rec=[]
for l in open(sys.argv[3]+'/Mesh-Feeds/full-schemas.txt'):
    m=re.match(r'^(.+):(\d+) ■ ([^:|]+): (.*)$',l.strip())
    if not m or 'Mesh' not in m[1]: 
        continue
    if ' <- ' not in m[4]: print('no schema',l[:80]);continue
    e,b=m[4].split(' <- ',1); g=re.search(r'guarded by (\w+)',b)
    rec.append((m[1].split('+')[-1],int(m[2]),atoms(e),[a for a in atoms(b) if not a.startswith('identity')],g and g[1],m[3]))
print(len(paper),len(rec))
for r in rec:
    print('ok ' if r[:5] in paper else 'DIFF',r[0],r[1],r[5])
    if r[:5] not in paper: print(r, [p for p in paper if p[:2]==r[:2]])
for p in paper:
    if p not in [r[:5] for r in rec]: print('paper only',p)
