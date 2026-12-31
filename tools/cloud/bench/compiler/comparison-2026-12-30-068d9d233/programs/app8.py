import statistics as S
s=open('/root/perf/bin/app_grow.py').read(); exec(s[:s.index("for c in ('friendship'")])
for n in (1,4,8):
    d=[]
    for _ in range(3):
        a,ra,_x=run('coins',[goal(n,2)]); b,rb,_y=run('coins',[goal(n,8)]); d.append((b-a)/6*1000)
    print('contacts',n,'a payment %.0f ms (%.0f-%.0f)'%(S.median(d),min(d),max(d)),(rb[0]-ra[0])//6)
