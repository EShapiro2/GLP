import sys,re,subprocess,collections
src=open('/root/perf/bin/acts3.py').read(); exec(src[:src.index('for lab,c,pre,f in')])
cases=(('Swap of Coins','coins',lambda k:None,swap),('Swap of Bonds','bonds',lambda k:None,swap),('Redeem of Coins','coins',lambda k:k.swap('alice','bob','coin',J,'coin',J),redeem),('Redeem bond, and coin against bond','bonds',lambda k:k.issue('bob','bond(0)',3),bonds))
for lab,c,pre,f in cases:
    k=start(c); pre(k); n=len(k.lab); f(k); g=k.goals()
    o=subprocess.run(['/root/perf/bin/go.sh','old','v'+c,g[0]],capture_output=True,text=True).stdout
    w=subprocess.run(['/root/perf/bin/go.sh','new',c,g[1]],capture_output=True,text=True).stdout
    acts=re.findall(r'^(?:GLP> )?act\((\w+)\(',w,re.M)
    print(lab,'| old refused',len(re.findall(r'^refused',o,re.M)),re.findall(r'^refused.*',o,re.M)[:1],'| new acts',len(acts),collections.Counter(acts[-20:]))
