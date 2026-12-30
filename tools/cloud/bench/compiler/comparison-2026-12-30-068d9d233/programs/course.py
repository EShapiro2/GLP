#!/usr/bin/env python3
"""course.py CONTRACT [LAST] -- the two goals of one course of acts, for the original and the new program.
A course is a list of acts; each is written once here and printed for each side, so both get the same requests."""
import sys
class Course:
    def __init__(s,c):
        s.c=c; s.old=[]; s.new=[]; s.lab=[]; s.h={}; s.k=0; s.den=c=='denominated_coins'
        s.d='dollar,' if s.den else ''; s.p='digital_'+c
        s.und={'friendship':['digital_identity','digital_acquaintance','digital_friendship']}.get(c,['digital_identity',s.p])
        s.acq='digital_acquaintance' if c=='friendship' else s.p
    def add(s,lab,o,n): s.lab.append(lab); s.old.append(o); s.new.append(n)
    def O(s,a,r): return [f'by({a},propose({r}))']
    def W(s,a,r): return [f'wills({a},{r})']
    def take(s,p,i,t,n):
        L=s.h[p,i,t]; x,s.h[p,i,t]=L[:n],L[n:]; assert len(x)==n,(p,i,t,n); return x
    def put(s,p,i,t,x): s.h[p,i,t]=x+s.h.get((p,i,t),[])
    def ids(s,x): return '['+','.join(x)+']'
    def join(s,a,t=False): s.add('Join',s.O(a,f'establish({a})'),[f'by({a},person(undertake))']+[f'wills({a},{u}_0({a}))' for u in s.und])
    def time(s,a,t): s.add('First time',[],[f'by({a},report([upto(time,[],{t})]))'])
    def meet(s,a,b): s.add('Meet',[],[f'by({a},person(meet({b})))'])
    def acq_(s,a,b): s.add('Acquaint',s.O(a,f'acquaint({a},{b})'),[f'by({a},person(meet({b})))']+s.W(a,f'{s.acq}_1({b},{a})'))
    def intro(s,a,b,c): s.add('Introduce',s.O(a,f'introduce({b},{a},{c})'),s.W(a,f'{s.acq}_2({a},{c},{b})'))
    def befriend(s,a,b): s.add('Befriend',s.O(a,f'befriend({a},{b})'),s.W(a,f'digital_friendship_1({b},{a})'))
    def unfriend(s,a,b): s.add('Unfriend',s.O(a,f'unfriend({a},{b})'),s.W(a,f'digital_friendship_2({b},{a})'))
    def issue(s,a,t,n,first=False):
        x=[f'n{s.k+i}' for i in range(n)]; s.k+=n; s.put(a,a,t,x)
        if s.den and first: s.add('First issue',s.O(a,f'first_issue({a},dollar,{s.ids(x)},{n})'),s.W(a,f'{s.p}_13({n},dollar,{a})'))
        else: s.add('Issue',s.O(a,f'issue({a},{t},{s.d}{s.ids(x)},{n})'),s.W(a,f'{s.p}_3({n},{s.d}{t},{a})'))
    def swap(s,a,b,t,n,t1,n1):
        x=s.take(a,a,t,n); y=s.take(b,b,t1,n1); s.put(b,a,t,x); s.put(a,b,t1,y)
        s.add('Swap',s.O(a,f'swap({a},{b},{a},{t},{s.d}{s.ids(x)},{n},{b},{t1},{n1})'),s.W(a,f'{s.p}_4_case_7({n1},{t1},{n},{s.d}{t},{b},{a})'))
    def pay(s,a,b,i,t,n):
        x=s.take(a,i,t,n); s.put(b,i,t,x)
        if i==a: s.add('Pay',s.O(a,f'pay({a},{b},{i},{t},{s.d}{s.ids(x)},{n})'),s.W(a,f'{s.p}_5_case_2({n},{s.d}{t},{b},{a})'))
        else: s.add('Pay',s.O(a,f'pay({a},{b},{i},{t},{s.d}{s.ids(x)},{n})'),s.W(a,f'{s.p}_5_case_1({n},{s.d}{t},{i},{b},{a})'))
    def payi(s,a,b,n):
        x=s.take(a,b,'coin',n); s.put(b,b,'coin',x)
        s.add('Pay issuer',s.O(a,f'pay_issuer({a},{b},coin,{s.d}{s.ids(x)},{n})'),s.W(a,f'{s.p}_9({n},{s.d}{b},{a})'))
    def dep(s,a,c,b,n):
        x=s.take(a,a,'coin',n); s.put((c,'e'),a,'coin',x)
        s.add('Deposit',s.O(a,f'deposit({a},{c},{a},coin,{s.d}{s.ids(x)},{n},{b},speech(utterance(the_goods_are_delivered),{a}))'),
          s.W(a,f'{s.p}_6_case_3(the_goods_are_delivered,{b},{n},{s.d}coin,{c},{a})'))
    def rel(s,a,c,b,n):
        x=s.take((c,'e'),a,'coin',n); s.put(b,a,'coin',x)
        s.add('Release',s.O(c,f'release({c},{b},{a},coin,{s.d}{a},speech(utterance(the_goods_are_delivered),{a}),{s.ids(x)},{n})'),
          s.W(c,f'{s.p}_7_case_2({n},the_goods_are_delivered,{s.d}coin,{a},{b},{c})'))
    def ret(s,a,c,b,n):
        x=s.take((c,'e'),a,'coin',n); s.put(a,a,'coin',x)
        s.add('Return',s.O(c,f'return({c},{a},{a},coin,{s.d}{b},speech(utterance(the_goods_are_delivered),{a}),{s.ids(x)},{n})'),
          s.W(c,f'{s.p}_8_case_4({n},the_goods_are_delivered,{b},{s.d}coin,{a},{c})'))
    def red(s,a,b):
        x=s.take(a,b,'coin',1); s.put(b,b,'coin',x); y=s.take(b,a,'coin',1); s.put(a,a,'coin',y)
        s.add('Redeem',s.O(a,f'redeem({a},{b},{s.d}{s.ids(x)},{a})'),s.W(a,f'{s.p}_10_case_2({s.d}{b},{a})'))
    def redcb(s,a,b,day):
        x=s.take(a,b,'coin',1); s.put(b,b,'coin',x); t=f'bond({day})'; s.put(a,b,t,s.take(b,b,t,1))
        s.add('Redeem coin against bond',s.O(a,f'redeem_coin_against_bond({a},{b},{s.ids(x)},{b},{day})'),s.W(a,f'{s.p}_15_case_3({day},{b},{a})'))
    def redb(s,a,b,day):
        t=f'bond({day})'; x=s.take(a,b,t,1); s.put(b,b,t,x); s.put(a,b,'coin',s.take(b,b,'coin',1))
        s.add('Redeem bond',s.O(a,f'redeem_bond({a},{b},{day},{s.ids(x)},{b})'),s.W(a,f'{s.p}_16_case_3({day},{b},{a})'))
    def redbb(s,a,b,day,term):
        t=f'bond({day})'; x=s.take(a,b,t,1); s.put(b,b,t,x); u=f'bond({term})'; s.put(a,b,u,s.take(b,b,u,1))
        s.add('Redeem bond against bond',s.O(a,f'redeem_bond_against_bond({a},{b},{day},{s.ids(x)},{b},{term})'),s.W(a,f'{s.p}_17_case_3({term},{day},{b},{a})'))
    def goals(s,n=None):
        n=len(s.lab) if n is None else n; ps='[alice,bob,carol]'
        f=lambda L:f"bench({getattr(s,'who',ps)},[{','.join(x for l in L[:n] for x in l)}])."
        return f(s.old),f(s.new)
def course(c):
    k=Course(c); a,b,x='alice','bob','carol'
    for p in (a,b,x): k.join(p)
    if c=='bonds':
        for p in (a,b,x): k.time(p,1)
    k.acq_(a,b); k.acq_(a,x)
    k.intro(a,b,x)
    if c=='friendship': k.befriend(a,b); k.befriend(a,x); k.unfriend(a,b)
    else:
        k.acq_(b,x)
        k.issue(a,'coin',5,True); k.issue(b,'coin',5,True); k.issue(x,'coin',5,True); 
        if k.den: k.issue(a,'coin',5)
        k.swap(a,b,'coin',2,'coin',2); k.pay(a,b,a,'coin',1); k.pay(b,x,a,'coin',1); k.payi(x,a,1); k.dep(a,x,b,2); k.rel(a,x,b,1); k.ret(a,x,b,1); k.red(a,b)
        if c=='bonds': k.issue(b,'bond(0)',3); k.issue(b,'bond(9)',3); k.redcb(a,b,0); k.redb(a,b,0); k.redcb(a,b,0); k.redbb(a,b,0,9)
    return k
if __name__=='__main__':
    o,n=course(sys.argv[1]).goals(int(sys.argv[2]) if len(sys.argv)>2 else None); print(o); print(n)
