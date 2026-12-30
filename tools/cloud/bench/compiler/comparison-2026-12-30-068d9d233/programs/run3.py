#!/usr/bin/env python3
"""run3.py [ROUNDS] -- load, the course, and a repeated act, one run at a time and nothing else running, both sides in turn."""
import sys,subprocess,re,json,time,os,statistics as S
sys.path.insert(0,'/root/perf/bin'); import course
R=int(sys.argv[1]) if len(sys.argv)>1 else 3; C=['friendship','coins','denominated_coins','bonds']; J=30
def rep(c):
    k=course.course(c); base=len(k.lab)
    if c=='friendship':
        for i in range(J): (k.befriend if i%2==0 else k.unfriend)('alice','bob')
    else:
        k.pay('alice','bob','alice','coin',1); k.lab.pop(); o=k.old.pop(); n=k.new.pop()   # alice's coin goes to bob and comes back
        k.old[-1]+=o; k.new[-1]+=n
        for i in range(J):
            k.pay('bob','carol','alice','coin',1) if i%2==0 else k.pay('carol','bob','alice','coin',1)
    return k,base
def go(side,c,g):
    t=time.monotonic(); p=subprocess.Popen(['/root/perf/bin/go.sh',side,c]+g,stdout=subprocess.PIPE,text=True); o=p.stdout.read(); _,st,ru=os.wait4(p.pid,0); w=time.monotonic()-t
    m=re.findall(r'^reductions (\d+)',o,re.M); ms=re.findall(r'messages\((\d+)\)',o)
    return dict(wall=w,mb=ru.ru_maxrss/1024,red=int(m[-1]) if m else 0,msg=int(ms[-1]) if ms else 0)
res={}
for r in range(R):
    for c in C:
        k,base=rep(c); 
        for side in ('old','new'):
            i=side=='new'
            for what,g in (('load',[]),('course',[course.course(c).goals()[i]]),('base',[k.goals(base)[i]]),('repeat',[k.goals()[i]])):
                res.setdefault(f'{c}/{side}/{what}',[]).append(go(side,c,g))
json.dump(res,open('/root/perf/out/run3'+__import__('os').environ.get('TAG','')+'.json','w'))
md=lambda k,f:S.median(x[f] for x in res[k]); sp=lambda k,f:max(x[f] for x in res[k])/max(1e-9,min(x[f] for x in res[k]))
for c in C:
    for s in ('old','new'):
        k=f'{c}/{s}/'; n=len(course.course(c).lab); L=md(k+'load','wall'); run=md(k+'course','wall')-L
        per=S.median(b['wall']-a['wall'] for a,b in zip(res[k+'base'],res[k+'repeat']))/J; pr=(res[k+'repeat'][0]['red']-res[k+'base'][0]['red'])/J; pm=(res[k+'repeat'][0]['msg']-res[k+'base'][0]['msg'])/J
        print(f'{c:18}{s} load {L:.2f}s  course {run:.2f}s ({1000*run/n:.0f} ms an act)  repeated act {1000*per:.0f} ms {pr:.0f} red {pm:.1f} msg  mem {md(k+"course","mb"):.0f}/{md(k+"repeat","mb"):.0f} MB  spread load {sp(k+"load","wall"):.2f} repeat {sp(k+"repeat","wall"):.2f}')
