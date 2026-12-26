"""The four cases of docs/reviews/gff-pr-269-clauses-2026-12-26.md, taken act by act on the printed schemas of Mesh Feeds.

usage: python3 cases.py <programs/gff/sim/mesh-acts of pull request 270> <record of Mesh Feeds>

The record is what programs/gff/cascade-drafts.sh of pull request 269 prints.  `do` takes an act only if every atom of
its schema holds; `possible` lists the acts no person wills that can be taken.  GFF T10, 2026-12-26.
"""
import sys
MODEL, RECORD = sys.argv[1:3]
sys.path.insert(0, MODEL)
import mesh_acts as M  # noqa: E402
S = {s.name: s for s in M.load_schemas(RECORD)}
S={s.name:s for s in M.load_schemas('/tmp/rec/Mesh-Feeds')}
class W:
    def __init__(w,names):
        w.st=M.State()
        for n in names: w.st.add(n,'identity',()); w.st.add(n,'person',())
    def fails(w,act,**b):
        sc=S[act]; f=[a for r in sc.parts for a in M.part_fails(w.st,sc,r,b)]
        if not M.distinct_ok(sc,b): f.append('distinct')
        return f
    def do(w,act,**b):
        f=w.fails(act,**b); assert not f,(act,b,f); M.apply(w.st,S[act],b)
    def ptr(w,x,l): return [t[0] for t in w.st.tuples(x,'pointer') if t[1]==l]
    def links(w,x,l): return [y for y in w.ptr(x,l) if w.st.has(y,'pointer',(x,l))]
    def possible(w,names,l='dave'):
        out=[]
        for n,sc in S.items():
            if sc.guarded: continue
            for x in names:
                for b in M.candidates(w.st,sc,x):
                    if not [1 for r in sc.parts for a in M.part_fails(w.st,sc,r,b)]: out.append((n,b))
        return out
    def friends(w,*ps):
        for a,b in ps: w.do('acquaint',Alice=a,Bob=b); w.do('befriend',Alice=a,Bob=b)
    def link(w,a,b): w.do('ask',Alice=a,Bob=b,Dave='dave'); w.do('grant',Bob=b,Alice=a,Dave='dave',Hop=0)
N='alice bob carol dave erin'.split()
print('--- 1 friend of the author leaves')
w=W(N); w.friends(('alice','dave'),('bob','dave'),('carol','dave'),('erin','dave'),('alice','bob'),('alice','carol'),('alice','erin'))
w.do('labeled_point_friend',Alice='alice',Bob='bob',Dave='dave',Erin='dave'); w.do('follow',Alice='alice',Bob='bob',Dave='dave')
w.link('alice','carol'); w.link('alice','erin'); w.do('unfollow',Alice='alice',Dave='dave')
print('pointers',w.ptr('alice','dave'),'links',w.links('alice','dave')); print('possible',w.possible(N))
w.do('leave_as_a_friend_of_the_author',Alice='alice',Bob='carol',Carol='erin',Dave='dave'); print('after: links',w.links('alice','dave'))
print('--- 2 leaver with a one-way pointer keeps her last link')
w=W(N); w.friends(('bob','dave'),('carol','dave'),('alice','bob'),('alice','carol'))
w.do('labeled_point_friend',Alice='alice',Bob='bob',Dave='dave',Erin='dave'); w.do('follow',Alice='alice',Bob='bob',Dave='dave')
w.link('alice','carol'); w.do('unfollow',Alice='alice',Dave='dave')
print('pointers',w.ptr('alice','dave'),'links',w.links('alice','dave'),'possible',w.possible(N))
print('--- 3 two partners, one with a one-way pointer to the other')
w=W(N); w.friends(('carol','dave'),('bob','carol'),('alice','bob'),('alice','carol'))
w.do('labeled_point_friend',Alice='bob',Bob='carol',Dave='dave',Erin='dave')
w.do('follow',Alice='alice',Bob='carol',Dave='dave'); w.link('alice','bob'); w.link('alice','carol'); w.do('unfollow',Alice='alice',Dave='dave')
print('bob',w.ptr('bob','dave'),'carol',w.ptr('carol','dave'),'alice links',w.links('alice','dave'),'possible',w.possible(N))
for a in('leave','leave_linked_partners'): print(a,[w.fails(a,Alice='alice',Bob=x,Carol=y,Dave='dave') for x,y in(('bob','carol'),('carol','bob'))])
print('--- 4 decline on a one-way pointer (Decline clause: a Dave-link)')
w=W(N); w.friends(('bob','dave'),('alice','bob'),('carol','dave'),('alice','carol'))
w=W(N); w.friends(('alice','dave'),('alice','bob')); w.do('labeled_point_friend',Alice='bob',Bob='alice',Dave='dave',Erin='dave')
w.do('follow',Alice='alice',Bob='bob',Dave='dave'); w.do('ask',Alice='alice',Bob='bob',Dave='dave')
print('bob',w.ptr('bob','dave'),'alice',w.ptr('alice','dave'),'possible',[p[0] for p in w.possible(N)],'link',w.links('bob','dave'))
