#!/usr/bin/env python3
"""gen.py --- writes programs/sglp/lbm/Coins_sglp.glp (or the file named second), the sGLP source of a simulation of the Coins contract
(GC, "Grassroots Currencies"; programs/currencies/coins/Coins.txt) as an everyday market, over the
canonical CVA platform of cascade/Coins, in the term form the transformation reads.

Every act the contract allows is used: Establish, Acquaint, Introduce (Knowledge), Issue, Swap, Pay,
Deposit/Release/Return (Notes), Pay issuer and Redeem (Coins); Pricing (Coins:3) is the persons' policy:
each person sells one good priced in their own coins.  A purchase is: the buyer pays the seller the price
in the seller's coins (Pay issuer), or deposits them with a third person in escrow for the seller, who
releases them (or, now and then, returns them); the seller then "gives" the good, which only the
simulation records (it is not an act of the contract).  No failures.

Run: python3 programs/sglp/lbm/coins/gen.py N [out-file [minutes]]
No clock: the harness of every canonical platform (programs/sglp/cva) shows the persons no time."""
import os, re, sys
def t(s):
    toks=re.findall(r"'[^']*'|\"[^\"]*\"|[A-Z_][A-Za-z0-9_]*\??|[a-z][A-Za-z0-9_]*|-?\d+(?:\.\d+)?|[()\[\],|]|\s+",s)
    assert ''.join(toks)==s,(s,''.join(toks))
    return ''.join("var('%s')"%x if re.fullmatch(r"[A-Z_][A-Za-z0-9_]*\??",x) else x for x in toks)
L=[]
def comment(s): L.append("   %% "+s)
def raw(s): L.append("   "+s+",")
def decl(s): L.append("   decl(%s),"%s)
def cl(h,g="",b=""): L.append("   clause(%s, [%s], [%s]),"%(t(h),t(g),t(b)))
TOWNS=[3,6,10]
N=int(sys.argv[1]) if len(sys.argv)>1 else 6
assert N in TOWNS, "N is 3, 6 or 10: the run declaration's census mk_town<N>"
OUT=sys.argv[2] if len(sys.argv)>2 else os.path.join(os.path.dirname(os.path.abspath(__file__)),"..","Coins_sglp.glp")
H=int(sys.argv[3]) if len(sys.argv)>3 else 30
NAMES=['alice','bob','carol','dave','erin','frank','grace','heidi','ivan','judy']
GOODS=[('apples',2),('bread',3),('milk',1),('eggs',2),('cheese',4),('fish',3),('honey',2),('jam',1),('nuts',2),('tea',3)]
FIRST=20; BATCH=10
L.append('''%% ---------------------------------------------------------------------------
%% Coins_sglp.glp --- (LBM, Ohad, 2026-11-29): an everyday market on the
%% Coins contract (GC; programs/currencies/coins/Coins.txt) under sGLP, over the
%% canonical CVA platform of cascade/Coins, with the harness of every canonical
%% platform (programs/sglp/cva).  Written by programs/sglp/lbm/coins/gen.py.
%%
%% Three censuses, mk_town3, mk_town6 and mk_town10: the first 3, 6 or 10 of
%% %s; the run declaration names one
%% (programs/sglp/lbm/coins/record.sh puts it in place).
%% Each sells one good, priced in their own coins (Coins:3 Pricing): %s.
%% Getting to know: each person acquaints the next one round the ring; later
%% persons acquaint others at random and introduce friends to friends.
%% Issue: %d coins of one's own when holding no coin at all, %d more whenever
%% one holds fewer than 3 of one's own; a coin's identifier is a number: a
%% hundred times a draw of 1..9999999 from the tick's seed, plus 1, 2, ...
%% Every ~10 s a person: hands on coins held in escrow (Release, or Acquaint the
%% beneficiary where a Release to it was refused; 1 in 10 Return);
%% else buys (half the ticks) from a person it knows: Pay issuer of the price in
%% the seller's coins, or 1 in 5 by Deposit with a third person for the seller;
%% short of the seller's coins it swaps its own for them with the seller (Swap)
%% or redeems a third person's coin against the seller's (Redeem), not asking
%% again a person whose refusal showed it held none; a refused Swap or Deposit
%% makes it acquaint the other first (Introduce is one way); or introduces
%% a friend to a friend (Introduce), pays a friend a coin it holds (Pay),
%% acquaints someone new (Acquaint), or idles.  Every approval is yes.
%% ---------------------------------------------------------------------------

exported procedure source(SglpTerms).
source(['''%(', '.join(NAMES),', '.join('%s %s for %d'%(n,g,p) for n,(g,p) in zip(NAMES,GOODS)),FIRST,BATCH))
raw("type('MkAttr', [others('List'('Key')), next('Key')])")
raw("type('Person', [person('Key', 'Constant', 'List'('MkAttr'))])")
raw("type('MkPick', [pick('Key'), nothing])")
raw("type('MkEsc', [esc('Key', 'Key', 'Key', 'Speech', 'Constant'), none])")
comment("THE CENSUS.")
for n in TOWNS:
    decl("mk_town%d(dual('Integer'), 'List'('Person'))"%n)
    cl("mk_town%d(_, Ps?)"%n,"","mk_keys%d(Ks), mk_keys%d(Ks2), mk_persons(Ks?, Ks2?, Ps)"%(n,n))
    decl("mk_keys%d('List'('Key'))"%n); cl("mk_keys%d([%s])"%(n,', '.join(NAMES[:n])))
comment("mk_next(All?, Me?, Nx): the person after Me round the ring All.")
decl("mk_next(dual('List'('Key')), dual('Key'), 'Key')")
cl("mk_next(All, Me, Nx?)","ground(All?)","mk_after(All?, All?, Me?, Nx)")
decl("mk_after(dual('List'('Key')), dual('List'('Key')), dual('Key'), 'Key')")
cl("mk_after([X, Y|_], _, Me, Y?)","'=?='(X?, Me?)","true")
cl("mk_after([X], [F|_], Me, F?)","'=?='(X?, Me?)","true")
cl("mk_after([_|Xs], All, Me, Nx?)","otherwise","mk_after(Xs?, All?, Me?, Nx)")
cl("mk_after([], _, _, nobody)")
comment("mk_range(B?, N?, Ids): the N coin identifiers B+1 ... B+N, B a hundred times a number of 1..9999999 drawn from the tick's seed, so that two issues of a person share none but by a chance of about one in ten million.")
decl("mk_range(dual('Integer'), dual('Integer'), 'List'('Constant'))")
cl("mk_range(_, 0, [])")
cl("mk_range(B, N, [I?|Is?])","'>'(N?, 0), integer(B?)","':='(I, '+'(B?, 1)), ':='(B1, '+'(B?, 1)), ':='(N1, '-'(N?, 1)), mk_range(B1?, N1?, Is)")
comment("mk_price(Q?, P): Q's price, in Q-coins (Coins:3 Pricing).")
decl("mk_price(dual('Key'), 'Integer')")
for n,(g,p) in zip(NAMES,GOODS): cl("mk_price(%s, %d)"%(n,p))
cl("mk_price(_, 1)","otherwise","true")
decl("mk_persons(dual('List'('Key')), dual('List'('Key')), 'List'('Person'))")
cl("mk_persons([], _, [])")
cl("mk_persons([Me|Ks], All, [person(Me?, agent, [others(Os?), next(Nx?)])|Ps?])",
   "ground(Me?), ground(All?)","mk_without(All?, Me?, Os), mk_next(All?, Me?, Nx), mk_persons(Ks?, All?, Ps)")
decl("mk_without(dual('List'('Key')), dual('Key'), 'List'('Key'))")
cl("mk_without([], _, [])"); cl("mk_without([X|Xs], Y, Zs?)","'=?='(X?, Y?), ground(Y?)","mk_without(Xs?, Y?, Zs)"); cl("mk_without([X|Xs], Y, [X?|Zs?])","otherwise, ground(Y?)","mk_without(Xs?, Y?, Zs)")
for nm,ctor,ty,d in [("mk_others","others","'List'('Key')","[]"),("mk_nextof","next","'Key'","nobody")]:
    decl("%s(dual('List'('MkAttr')), %s)"%(nm,ty)); cl("%s([], %s)"%(nm,d)); cl("%s([%s(V)|_], V?)"%(nm,ctor)); cl("%s([_|As], V?)"%nm,"otherwise","%s(As?, V)"%nm)
comment("What the last view shows: its atoms.")
decl("mk_view(dual('List'('Output')), 'List'('Atom'))")
cl("mk_view([], [])")
cl("mk_view([view(_, A, _, _, _)|_], A?)")
cl("mk_view([refused(_, _, _)|L], A?)","","mk_view(L?, A)")
def finder(nm,pat,res,none,ty):
    decl("%s(dual('List'('Atom')), %s)"%(nm,ty)); cl("%s([], %s)"%(nm,none)); cl("%s([%s|_], %s)"%(nm,pat,res)); cl("%s([_|As], R?)"%nm,"otherwise","%s(As?, R)"%nm)
finder("mk_has_id","identity","yes","no","'Constant'")
finder("mk_any_note","note(_, _, _)","yes","no","'Constant'")
decl("mk_escrow(dual('List'('Atom')), 'MkEsc')")
cl("mk_escrow([], none)"); cl("mk_escrow([escrow_note(D, _, Al, Bo, Co, I)|_], esc(D?, Al?, Bo?, Co?, I?))"); cl("mk_escrow([_|As], R?)","otherwise","mk_escrow(As?, R)")
decl("mk_knows(dual('List'('Atom')), 'List'('Key'))")
cl("mk_knows([], [])"); cl("mk_knows([knows(Q)|As], [Q?|Qs?])","","mk_knows(As?, Qs)"); cl("mk_knows([_|As], Qs?)","otherwise","mk_knows(As?, Qs)")
decl("mk_count(dual('List'('Atom')), dual('Key'), 'Integer')")
cl("mk_count([], _, 0)")
cl("mk_count([note(Q1, _, _)|As], Q, N?)","'=?='(Q1?, Q?), ground(Q?)","mk_count(As?, Q?, N1), ':='(N, '+'(N1?, 1))")
cl("mk_count([_|As], Q, N?)","otherwise","mk_count(As?, Q?, N)")
decl("mk_take(dual('List'('Atom')), dual('Key'), dual('Integer'), 'List'('Constant'))")
cl("mk_take(_, _, 0, [])")
cl("mk_take([], _, K, [])","'>'(K?, 0)","true")
cl("mk_take([note(Q1, _, I)|As], Q, K, [I?|Is?])","'>'(K?, 0), '=?='(Q1?, Q?), ground(Q?)","':='(K1, '-'(K?, 1)), mk_take(As?, Q?, K1?, Is)")
cl("mk_take([_|As], Q, K, Is?)","otherwise, '>'(K?, 0)","mk_take(As?, Q?, K?, Is)")
comment("mk_issuers(As?, Acc?, Is): the issuers of the coins held not in Acc, each once.")
decl("mk_issuers(dual('List'('Atom')), dual('List'('Key')), 'List'('Key'))")
cl("mk_issuers([], _, [])")
cl("mk_issuers([note(Q, _, _)|As], Acc, Is?)","ground(Q?), ground(Acc?)","mk_mem(Q?, Acc?, In), mk_issuers1(In?, Q?, As?, Acc?, Is)")
cl("mk_issuers([_|As], Acc, Is?)","otherwise","mk_issuers(As?, Acc?, Is)")
decl("mk_issuers1(dual('Constant'), dual('Key'), dual('List'('Atom')), dual('List'('Key')), 'List'('Key'))")
cl("mk_issuers1(yes, _, As, Acc, Is?)","","mk_issuers(As?, Acc?, Is)")
cl("mk_issuers1(no, Q, As, Acc, [Q?|Is?])","ground(Q?), ground(Acc?)","mk_issuers(As?, [Q?|Acc?], Is)")
decl("mk_mem(dual('Key'), dual('List'('Key')), 'Constant')")
cl("mk_mem(_, [], no)"); cl("mk_mem(X, [Y|_], yes)","'=?='(X?, Y?)","true"); cl("mk_mem(X, [_|Ys], R?)","otherwise","mk_mem(X?, Ys?, R)")
decl("mk_missing(dual('List'('Key')), dual('List'('Key')), 'List'('Key'))")
cl("mk_missing([], _, [])")
cl("mk_missing([X|Xs], Ks, Ms?)","ground(X?), ground(Ks?)","mk_mem(X?, Ks?, In), mk_missing1(In?, X?, Xs?, Ks?, Ms)")
decl("mk_missing1(dual('Constant'), dual('Key'), dual('List'('Key')), dual('List'('Key')), 'List'('Key'))")
cl("mk_missing1(yes, _, Xs, Ks, Ms?)","","mk_missing(Xs?, Ks?, Ms)")
cl("mk_missing1(no, X, Xs, Ks, [X?|Ms?])","","mk_missing(Xs?, Ks?, Ms)")
decl("mk_len(dual('List'('Key')), 'Integer')")
cl("mk_len([], 0)"); cl("mk_len([_|Xs], N?)","","mk_len(Xs?, N1), ':='(N, '+'(N1?, 1))")
decl("mk_nth(dual('Integer'), dual('List'('Key')), 'MkPick')")
cl("mk_nth(_, [], nothing)"); cl("mk_nth(1, [X|_], pick(X?))"); cl("mk_nth(K, [_|Xs], P?)","otherwise","':='(K1, '-'(K?, 1)), mk_nth(K1?, Xs?, P)")
decl("mk_pick(dual('List'('Key')), dual('Integer'), 'MkPick')")
cl("mk_pick([], _, nothing)")
cl("mk_pick([X|Xs], S, P?)","ground(X?), ground(Xs?)","mk_len([X?|Xs?], N), random(S?, N?, K, _), mk_nth(K?, [X?|Xs?], P)")

comment("What the person's refusals tell it: mk_rs(K?, Rs), the proposals refused among the last K outputs to the person (seen).  A refused Swap, Deposit or Release says the other does not know the person, and the person acquaints them (Introduce makes knowing one way; Acquaint makes it both ways, Knowledge:2 and 3); a refused Redeem of an X-coin against a B-coin says X held no B-coin, as X's disclosure would (GC, The Graph of Holdings), and the person does not ask X again while it remembers.")
decl("mk_rs(dual('Integer'), 'List'('Proposal'))")
cl("mk_rs(K, Rs?)","","seen(L), mk_refs(L?, K?, Rs)")
decl("mk_refs(dual('List'('Output')), dual('Integer'), 'List'('Proposal'))")
cl("mk_refs([], _, [])")
cl("mk_refs(_, 0, [])")
cl("mk_refs([refused(P, _, _)|L], K, [P?|Ps?])","'>'(K?, 0)","':='(K1, '-'(K?, 1)), mk_refs(L?, K1?, Ps)")
cl("mk_refs([_|L], K, Ps?)","otherwise, '>'(K?, 0)","':='(K1, '-'(K?, 1)), mk_refs(L?, K1?, Ps)")
comment("mk_ref(Rs?, Kind?, Me?, Q?, R): yes if Rs holds Me's refused Swap with Q, Deposit with Q as escrow holder, or Release to Q, as Kind is swap, deposit or release.")
decl("mk_ref(dual('List'('Proposal')), dual('Constant'), dual('Key'), dual('Key'), 'Constant')")
cl("mk_ref([], _, _, _, no)")
cl("mk_ref([swap(M, Q1, _, _, _, _, _, _, _)|_], swap, Me, Q, yes)","'=?='(M?, Me?), '=?='(Q1?, Q?)","true")
cl("mk_ref([deposit(M, Q1, _, _, _, _, _, _)|_], deposit, Me, Q, yes)","'=?='(M?, Me?), '=?='(Q1?, Q?)","true")
cl("mk_ref([release(M, Q1, _, _, _, _, _, _)|_], release, Me, Q, yes)","'=?='(M?, Me?), '=?='(Q1?, Q?)","true")
cl("mk_ref([_|Rs], K, Me, Q, R?)","otherwise","mk_ref(Rs?, K?, Me?, Q?, R)")
comment("mk_badx(Rs?, Me?, B?, Xs): the X whose coins Me's refused Redeems in Rs asked to redeem against a B-coin.")
decl("mk_badx(dual('List'('Proposal')), dual('Key'), dual('Key'), 'List'('Key'))")
cl("mk_badx([], _, _, [])")
cl("mk_badx([redeem(M, X, _, B1)|Rs], Me, B, [X?|Xs?])","'=?='(M?, Me?), '=?='(B1?, B?), ground(Me?), ground(B?)","mk_badx(Rs?, Me?, B?, Xs)")
cl("mk_badx([_|Rs], Me, B, Xs?)","otherwise","mk_badx(Rs?, Me?, B?, Xs)")
decl("mk_minus(dual('List'('Key')), dual('List'('Key')), 'List'('Key'))")
cl("mk_minus([], _, [])")
cl("mk_minus([X|Xs], Ys, Zs?)","ground(X?), ground(Ys?)","mk_mem(X?, Ys?, In), mk_minus1(In?, X?, Xs?, Ys?, Zs)")
decl("mk_minus1(dual('Constant'), dual('Key'), dual('List'('Key')), dual('List'('Key')), 'List'('Key'))")
cl("mk_minus1(yes, _, Xs, Ys, Zs?)","","mk_minus(Xs?, Ys?, Zs)")
cl("mk_minus1(no, X, Xs, Ys, [X?|Zs?])","","mk_minus(Xs?, Ys?, Zs)")

comment("THE PROFILE.  One profile, a tick every ten seconds on average; every approval yes.")
raw("person(trader)"); raw("binds('Request', trader_request)"); raw("binds('Approval', trader_approval)")
decl("trader_request('Request', dual('Person'), dual('Integer'))")
cl("trader_request(R?, person(Me, _, As), S)","","rated(mk_tick(Me?, As?, S?, slot(R)), rate(6, minute))")
decl("trader_approval(dual('Approval'), dual('Person'), dual('Integer'))")
cl("trader_approval(approval(_, _, yes), _, _)")
SL="dual('Slot'('Request'))"
sig="dual('List'('Atom')), dual('Key'), dual('List'('MkAttr')), dual('Integer'), "+SL
decl("mk_tick(dual('Key'), dual('List'('MkAttr')), dual('Integer'), %s)"%SL)
cl("mk_tick(Me, As, S, slot(W?))","","seen(L), mk_view(L?, A), mk_d0(A?, Me?, As?, S?, slot(W))")
decl("mk_d0(%s)"%sig)
cl("mk_d0(A, Me, As, S, slot(W?))","ground(A?)","mk_has_id(A?, Id), mk_d1(Id?, A?, Me?, As?, S?, slot(W))")
decl("mk_d1(dual('Constant'), %s)"%sig)
cl("mk_d1(no, _, Me, _, _, slot(propose(establish(Me?))))")
cl("mk_d1(yes, A, Me, As, S, slot(W?))","ground(A?), ground(As?)","mk_knows(A?, Kn), mk_nextof(As?, Nx), mk_d1b(Nx?, Kn?, A?, Me?, As?, S?, slot(W))")
decl("mk_d1b(dual('Key'), dual('List'('Key')), %s)"%sig)
cl("mk_d1b(Nx, Kn, A, Me, As, S, slot(W?))","ground(Nx?)","mk_mem(Nx?, Kn?, In), mk_d2(In?, Nx?, A?, Me?, As?, S?, slot(W))")
comment("Round the ring: acquaint the next person first.")
decl("mk_d2(dual('Constant'), dual('Key'), %s)"%sig)
cl("mk_d2(no, Nx, _, Me, _, _, slot(propose(acquaint(Me?, Nx?))))")
cl("mk_d2(yes, _, A, Me, As, S, slot(W?))","ground(A?), ground(Me?)","mk_count(A?, Me?, Own), mk_any_note(A?, Any), mk_d3(Own?, Any?, A?, Me?, As?, S?, slot(W))")
comment("Issue: the first coins at the start; more at minute M when holding fewer than 3 of one's own.")
decl("mk_d3(dual('Integer'), dual('Constant'), %s)"%sig)
cl("mk_d3(_, no, _, Me, _, S, slot(propose(issue(Me?, coin, Is?, %d))))"%FIRST,"integer(S?)","random(S?, 9999999, K, _), ':='(B, '*'(K?, 100)), mk_range(B?, %d, Is)"%FIRST)
cl("mk_d3(Own, yes, _, Me, _, S, slot(propose(issue(Me?, coin, Is?, %d))))"%BATCH,"'<'(Own?, 3), integer(S?)","random(S?, 9999999, K, _), ':='(B, '*'(K?, 100)), mk_range(B?, %d, Is)"%BATCH)
cl("mk_d3(_, _, A, Me, As, S, slot(W?))","otherwise, ground(A?), ground(S?)","':='(S0, '+'(S?, 7919)), mk_escrow(A?, E), mk_d4(E?, S0?, A?, Me?, As?, S?, slot(W))")
comment("Escrow first: release a coin held in escrow to its beneficiary, or acquaint the beneficiary first where a Release to it was refused (Release needs the two to know each other, and a deposit does not); 1 in 10 return it to its depositor.")
decl("mk_d4(dual('MkEsc'), dual('Integer'), %s)"%sig)
cl("mk_d4(esc(D, Al, Bo, Co, I), S0, _, Me, _, _, slot(W?))","ground(S0?)","random(S0?, 10, R, _), mk_esc(R?, D?, Al?, Bo?, Co?, I?, Me?, slot(W))")
cl("mk_d4(none, S0, A, Me, As, _, slot(W?))","ground(S0?), ground(A?), ground(Me?)","random(S0?, 10, R, _), mk_knows(A?, Kn0), mk_without(Kn0?, Me?, Kn), mk_act(R?, Kn?, A?, Me?, As?, S0?, slot(W))")
decl("mk_esc(dual('Integer'), dual('Key'), dual('Key'), dual('Key'), dual('Speech'), dual('Constant'), dual('Key'), %s)"%SL)
cl("mk_esc(R, D, Al, Bo, Co, I, Me, slot(W?))","'<'(R?, 10), ground(Me?), ground(Bo?)","mk_rs(12, Rs), mk_ref(Rs?, release, Me?, Bo?, F), mk_rel(F?, D?, Al?, Bo?, Co?, I?, Me?, slot(W))")
cl("mk_esc(10, D, Al, Bo, Co, I, Me, slot(propose(return(Me?, Al?, D?, coin, Bo?, Co?, [I?], 1))))")
decl("mk_rel(dual('Constant'), dual('Key'), dual('Key'), dual('Key'), dual('Speech'), dual('Constant'), dual('Key'), %s)"%SL)
cl("mk_rel(no, D, Al, Bo, Co, I, Me, slot(propose(release(Me?, Bo?, D?, coin, Al?, Co?, [I?], 1))))")
cl("mk_rel(yes, _, _, Bo, _, _, Me, slot(propose(acquaint(Me?, Bo?))))")
comment("The everyday act: 1-5 buy, 6 introduce, 7 pay a friend, 8 acquaint someone new, 9-10 idle.")
asig="dual('Integer'), dual('List'('Key')), dual('List'('Atom')), dual('Key'), dual('List'('MkAttr')), dual('Integer'), "+SL
decl("mk_act(%s)"%asig)
cl("mk_act(R, Kn, A, Me, _, S0, slot(W?))","'=<'(R?, 5), ground(Kn?), ground(S0?)","':='(S1, '+'(S0?, 11)), mk_pick(Kn?, S1?, B), mk_buy(B?, R?, Kn?, A?, Me?, S0?, slot(W))")
cl("mk_act(6, Kn, _, Me, _, S0, slot(W?))","ground(Kn?), ground(S0?)","':='(S1, '+'(S0?, 11)), ':='(S2, '+'(S0?, 23)), mk_pick(Kn?, S1?, B), mk_intro(B?, Kn?, S2?, Me?, slot(W))")
cl("mk_act(7, Kn, A, Me, _, S0, slot(W?))","ground(Kn?), ground(S0?), ground(Me?), ground(A?)","':='(S1, '+'(S0?, 11)), mk_pick(Kn?, S1?, F), mk_gift(F?, A?, S0?, Me?, slot(W))")
cl("mk_act(8, Kn, _, Me, As, S0, slot(W?))","ground(Kn?), ground(S0?)","mk_others(As?, Os), mk_missing(Os?, Kn?, Ms), ':='(S1, '+'(S0?, 11)), mk_pick(Ms?, S1?, Q), mk_meet(Q?, Me?, slot(W))")
cl("mk_act(R, _, _, Me, _, _, slot(propose(establish(Me?))))","'>'(R?, 8)","true")
decl("mk_meet(dual('MkPick'), dual('Key'), %s)"%SL)
cl("mk_meet(pick(Q), Me, slot(propose(acquaint(Me?, Q?))))"); cl("mk_meet(nothing, Me, slot(propose(establish(Me?))))")
comment("Introduce: Me introduces a friend C to a friend B (B comes to know C), B consenting.")
decl("mk_intro(dual('MkPick'), dual('List'('Key')), dual('Integer'), dual('Key'), %s)"%SL)
cl("mk_intro(nothing, _, _, Me, slot(propose(establish(Me?))))")
cl("mk_intro(pick(B), Kn, S2, Me, slot(W?))","ground(B?)","mk_without(Kn?, B?, Kn2), mk_pick(Kn2?, S2?, C), mk_intro1(C?, B?, Me?, slot(W))")
decl("mk_intro1(dual('MkPick'), dual('Key'), dual('Key'), %s)"%SL)
cl("mk_intro1(pick(C), B, Me, slot(propose(introduce(B?, Me?, C?))))"); cl("mk_intro1(nothing, _, Me, slot(propose(establish(Me?))))")
comment("Pay a friend F one coin Me holds of a third person X (Notes:3), F consenting.")
decl("mk_gift(dual('MkPick'), dual('List'('Atom')), dual('Integer'), dual('Key'), %s)"%SL)
cl("mk_gift(nothing, _, _, Me, slot(propose(establish(Me?))))")
cl("mk_gift(pick(F), A, S0, Me, slot(W?))","ground(F?), ground(Me?), ground(A?), ground(S0?)","mk_issuers(A?, [Me?, F?], Is), ':='(S3, '+'(S0?, 37)), mk_pick(Is?, S3?, X), mk_gift1(X?, F?, A?, Me?, slot(W))")
decl("mk_gift1(dual('MkPick'), dual('Key'), dual('List'('Atom')), dual('Key'), %s)"%SL)
cl("mk_gift1(pick(X), F, A, Me, slot(propose(pay(Me?, F?, X?, coin, Ids?, 1))))","ground(X?)","mk_take(A?, X?, 1, Ids)")
cl("mk_gift1(nothing, _, _, Me, slot(propose(establish(Me?))))")
comment("Buy from B at B's price P in B-coins.  Holding P of them: pay issuer, or (R = 5) deposit them with a third friend E for B.  Short: swap own coins for B's with B, or redeem a third person's coin against B's.")
decl("mk_buy(dual('MkPick'), dual('Integer'), dual('List'('Key')), dual('List'('Atom')), dual('Key'), dual('Integer'), %s)"%SL)
cl("mk_buy(nothing, _, _, _, Me, _, slot(propose(establish(Me?))))")
cl("mk_buy(pick(B), R, Kn, A, Me, S0, slot(W?))","ground(B?), ground(A?)","mk_price(B?, P), mk_count(A?, B?, N), mk_buy1(N?, P?, B?, R?, Kn?, A?, Me?, S0?, slot(W))")
bsig="dual('Integer'), dual('Integer'), dual('Key'), dual('Integer'), dual('List'('Key')), dual('List'('Atom')), dual('Key'), dual('Integer'), "+SL
decl("mk_buy1(%s)"%bsig)
cl("mk_buy1(N, P, B, R, _, A, Me, _, slot(propose(pay_issuer(Me?, B?, coin, Ids?, P?))))","'>='(N?, P?), '<'(R?, 5), ground(B?), ground(P?), ground(A?)","mk_take(A?, B?, P?, Ids)")
cl("mk_buy1(N, P, B, 5, Kn, A, Me, S0, slot(W?))","'>='(N?, P?), ground(B?), ground(P?), ground(A?), ground(S0?)","mk_without(Kn?, B?, Kn2), ':='(S4, '+'(S0?, 41)), mk_pick(Kn2?, S4?, E), mk_take(A?, B?, P?, Ids), mk_dep(E?, B?, P?, Ids?, Me?, slot(W))")
cl("mk_buy1(N, P, B, _, _, A, Me, S0, slot(W?))","'<'(N?, P?), ground(B?), ground(P?), ground(A?), ground(S0?), ground(Me?)","':='(S5, '+'(S0?, 53)), random(S5?, 2, R2, _), mk_short(R2?, P?, B?, A?, Me?, S0?, slot(W))")
decl("mk_dep(dual('MkPick'), dual('Key'), dual('Integer'), dual('List'('Constant')), dual('Key'), %s)"%SL)
cl("mk_dep(pick(E), B, P, Ids, Me, slot(W?))","ground(Me?), ground(E?)","mk_rs(12, Rs), mk_ref(Rs?, deposit, Me?, E?, F), mk_dep1(F?, E?, B?, P?, Ids?, Me?, slot(W))")
cl("mk_dep(nothing, B, P, Ids, Me, slot(propose(pay_issuer(Me?, B?, coin, Ids?, P?))))")
decl("mk_dep1(dual('Constant'), dual('Key'), dual('Key'), dual('Integer'), dual('List'('Constant')), dual('Key'), %s)"%SL)
cl("mk_dep1(no, E, B, P, Ids, Me, slot(propose(deposit(Me?, E?, B?, coin, Ids?, P?, B?, speech(utterance('the goods are delivered'), Me?)))))","ground(B?), ground(Me?)","true")
cl("mk_dep1(yes, E, _, _, _, Me, slot(propose(acquaint(Me?, E?))))")
decl("mk_short(dual('Integer'), dual('Integer'), dual('Key'), dual('List'('Atom')), dual('Key'), dual('Integer'), %s)"%SL)
cl("mk_short(1, P, B, A, Me, _, slot(W?))","ground(Me?), ground(B?)","mk_rs(12, Rs), mk_ref(Rs?, swap, Me?, B?, F), mk_swap(F?, P?, B?, A?, Me?, slot(W))")
cl("mk_short(2, P, B, A, Me, S0, slot(W?))","ground(Me?), ground(B?), ground(A?), ground(S0?), ground(P?)","mk_issuers(A?, [Me?, B?], Is0), mk_rs(60, Rs), mk_badx(Rs?, Me?, B?, Bad), mk_minus(Is0?, Bad?, Is), ':='(S6, '+'(S0?, 67)), mk_pick(Is?, S6?, X), mk_redeem(X?, P?, B?, A?, Me?, slot(W))")
decl("mk_swap(dual('Constant'), dual('Integer'), dual('Key'), dual('List'('Atom')), dual('Key'), %s)"%SL)
cl("mk_swap(no, P, B, A, Me, slot(propose(swap(Me?, B?, Me?, coin, Ids?, P?, B?, coin, P?))))","ground(Me?), ground(B?), ground(P?), ground(A?)","mk_take(A?, Me?, P?, Ids)")
cl("mk_swap(yes, _, B, _, Me, slot(propose(acquaint(Me?, B?))))")
decl("mk_redeem(dual('MkPick'), dual('Integer'), dual('Key'), dual('List'('Atom')), dual('Key'), %s)"%SL)
cl("mk_redeem(pick(X), _, B, A, Me, slot(propose(redeem(Me?, X?, Ids?, B?))))","ground(X?)","mk_take(A?, X?, 1, Ids)")
cl("mk_redeem(nothing, P, B, A, Me, slot(W?))","ground(Me?), ground(B?)","mk_rs(12, Rs), mk_ref(Rs?, swap, Me?, B?, F), mk_swap(F?, P?, B?, A?, Me?, slot(W))")
raw("run(mk_town%d, [mix(tempo, [share(trader, 1.0)])], %d, minute, 1)"%(N,H))
L[-1]=L[-1].rstrip(',')
L.append("]).")
P=os.path.normpath(OUT); os.makedirs(os.path.dirname(P), exist_ok=True)
open(P,'w').write('\n'.join(L)+'\n')
print(P)
