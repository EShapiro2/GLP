# loc.py <tree> <base> <head> : lines added/removed in glp_runtime/lib, code / comment / blank
import subprocess,sys,collections
def cnt(tree,a,b,paths=('glp_runtime/lib',),byfile=False):
    d=subprocess.run(['git','-C',tree,'diff','--no-renames','-U0',a,b,'--',*paths] if b else ['git','-C',tree,'diff','--no-renames','-U0',a,'--',*paths],capture_output=True,text=True).stdout
    r=collections.defaultdict(collections.Counter); f=None
    for l in d.splitlines():
        if l.startswith('+++') or l.startswith('---'):
            if l[4:]!='/dev/null': f=l[6:]
            continue
        if l[:1] in '+-' and l:
            t=l[1:].strip(); k='blank' if not t else 'comment' if t.startswith('//') else 'code'
            r[f][l[0]+k]+=1
    return r
if __name__=='__main__':
    r=cnt(sys.argv[1],sys.argv[2],sys.argv[3] if len(sys.argv)>3 else None); T=collections.Counter()
    for f,c in sorted(r.items()):
        T+=c; print(f"{f.split('lib/')[-1]:34s} code +{c['+code']} -{c['-code']} = {c['+code']-c['-code']:+d} | comment +{c['+comment']} -{c['-comment']} = {c['+comment']-c['-comment']:+d}")
    print('TOTAL code',T['+code']-T['-code'],(T['+code'],T['-code']),'comment',T['+comment']-T['-comment'],'blank',T['+blank']-T['-blank'],'all',sum(v if k[0]=='+' else -v for k,v in T.items()))
