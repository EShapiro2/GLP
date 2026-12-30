import statistics as S,glob,collections
D=collections.defaultdict(list); M=collections.defaultdict(float)
for f in sorted(glob.glob('/root/perf/out/c33_[123].log')):
    buf=[]
    for l in open(f):
        n,w,u,mb,e=l.rstrip('\n').split('\t'); assert e=='0',l
        if n.startswith('repl:'): buf.append((n.split(':')[1],float(w),int(mb)))
        else:
            for s,x,m in buf: D[n,s].append(x); M[n]=max(M[n],m)
            D[n,'TOTAL'].append(float(w)); buf=[]
for k,v in D.items(): print(k[0],k[1],'%.1f'%S.median(v),'(%.1f-%.1f)'%(min(v),max(v)),int(M[k[0]]) if k[1]=='TOTAL' else '')
