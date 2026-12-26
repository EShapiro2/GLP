#!/usr/bin/env python3
"""replay.py --- a population whose persons repeat the course of one recorded sGLP run, so that two
compilers of contracts to vGLP get the same requests and the same answers (IVMAT's test cycle, Udi
approving, 2026-12-26 21:32 UTC; IVMAT T2 wrote it, sGLP T17 reviewed it, IVMAT_inbox 21:33 UTC).

  python3 -I tools/cloud/bench/compiler/replay.py <course> <interface.glp> <printed> <out>
      <horizon in seconds> <in-order|at-once>
  python3 -I tools/cloud/bench/compiler/replay.py --course <log>

<course> is the course of a run: of its log, the lines of the requests and of the answers;
--course prints it from the log.  <printed> has the profiles.glp and the population.glp that
transform.sh prints from an owner's source over <interface.glp>, the platform's, and <out> gets the
two files with the persons' profiles replaced by the course until the horizon.

The course is a list of events in the order of the log, each a request or an answer of one person.
They are the only rated goals of the run, one after the other, each at the mean rate of the course,
so the clock releases an event when the machine rests, and the times of the events come from the
seed alone.  Each event is a line of the log, "<time>\\t<agent>\\tevent\\t<request or answer>".

- The k-th request that the platform asks of a person is answered by the person's k-th request of
  the course, once its event is released; with none left it is never answered.
- An approval is answered at once, or, in order, the k-th at the person's k-th answer of the course,
  and at once where none is left.
- The answer to an act is the recorded one, by the act and by whether it is asked before the attempt,
  hello, or in it.  Where the person gave several answers to one, they are given in the recorded
  order, and the last again.  An act that the person never refused is approved."""
import collections,os,re,shutil,sys

sys.path.insert(0,os.path.dirname(os.path.abspath(__file__)))
from compare import split_top

def fields(log): return [p for p in (l.rstrip('\n').split('\t') for l in open(log)) if len(p)==4]

def course(log):
    """The lines of a run's log that its course has."""
    return ['\t'.join(p) for p in fields(log) if p[2] in ('Request?','Approval')]

def questions(interface):
    """The forms of an approval's question, Asking, that the platform defines, each its functor, the
    types of its arguments, and the place of the act: the argument of type Class or Proposal."""
    text=open(interface).read()
    def alternatives(name):
        m=re.search(rf"^ *type\('{name}', \[(.*)\]\),?$",text,re.M)
        if not m: sys.exit(f'replay.py: {interface} has no type {name}')
        return split_top(m[1])
    out=[]
    for alt in alternatives('Asking'):
        for f in [alt] if '(' in alt else alternatives(alt.strip("'")):
            name,args=f[:f.index('(')],[x.strip("'") for x in split_top(f[f.index('(')+1:-1])]
            at=[i for i,t in enumerate(args) if t in ('Class','Proposal')]
            if len(at)!=1: sys.exit(f'replay.py: the question {f} of {interface} has not one act')
            out.append((name,args,at[0]))
    return out

def quoted(term):
    """The term with the strings of its utterances quoted, which the log prints bare."""
    return re.sub(r'utterance\(([^()"]*)\)',r'utterance("\1")',term)

PERSONS='''procedure(X) seats(Integer?, List(Person)?, Stream(Event)?, MutualRef?, MutualRef?, Stream(Key), Stream(Seat(X))).
seats(_, [], _, _, _, [], []).
seats(A, [person(K, _, _)|Ps], Es, Mon, Log, [K?|Ks?], [seat(K?, Asks, O)|Ss?]) :- integer(A?), ground(K?) |
    mine(A?, Es?, Rs, Ts, Es1),
    start_screen(A?, O?, Mon?, Log?, _),
    recorded(A?, Ws),
    asked(A?, Asks?, Rs?, Ts?, Ws?, Mon?, Log?),
    A1 := A? + 1,
    seats(A1?, Ps?, Es1?, Mon?, Log?, Ks, Ss).

%% The course: its events in order, each of an agent, released one at a time by the clock.
Do    ::= request(Request) ; answer.
Event ::= event(Integer, Do).
procedure script(List(Event)).
script([%(events)s]).
%% chain(Es?, Mon?, Log?, Out): the events Es, each put on Out and in the log once the clock releases it.
procedure chain(List(Event)?, MutualRef?, MutualRef?, Stream(Event)).
chain([E|Es], Mon, Log, Out?) :- rated(%(rate)r, T), released(T?, E?, Es?, Mon?, Log?, Out).
chain([], _, _, []).
procedure released(Token?, Event?, List(Event)?, MutualRef?, MutualRef?, Stream(Event)).
released(go(_), event(A, request(R)), Es, Mon, Log, [event(A?, request(R?))|Out?]) :- integer(A?) | noted(A?, request, Mon?, Log?), chain(Es?, Mon?, Log?, Out).
released(go(_), event(A, answer), Es, Mon, Log, [event(A?, answer)|Out?]) :- integer(A?) | noted(A?, answer, Mon?, Log?), chain(Es?, Mon?, Log?, Out).
released(stop, _, _, _, _, []).
procedure noted(Integer?, Constant?, MutualRef?, MutualRef?).
noted(A, K, Mon, Log) :- stream_append(time(Time), Mon?, _), stream_append(entry(Time?, A?, event, K?), Log?, _).
%% mine(A?, Es?, Rs, Ts, Os): of the events Es, the requests Rs of the agent A and its answers Ts, and the events Os of the others.
procedure mine(Integer?, Stream(Event)?, Stream(Request), Stream(Constant), Stream(Event)).
mine(A, [event(B, request(R))|Es], [R?|Rs?], Ts?, Os?) :- A? =:= B? | mine(A?, Es?, Rs, Ts, Os).
mine(A, [event(B, answer)|Es], Rs?, [answer|Ts?], Os?) :- A? =:= B? | mine(A?, Es?, Rs, Ts, Os).
mine(A, [event(B, D)|Es], Rs?, Ts?, [event(B?, D?)|Os?]) :- A? =\\= B? | mine(A?, Es?, Rs, Ts, Os).
mine(_, [], [], [], []).

%% asked(A?, Asks?, Rs?, Ts?, Ws?, Mon?, Log?): the questions of the agent A, answered by its requests Rs, at its answers Ts, by its recorded answers Ws.
procedure asked(Integer?, Stream(Ask)?, Stream(Request)?, Stream(Constant)?, List(Answered)?, MutualRef?, MutualRef?).
asked(A, [ask('Request?', request_r(E?))|As], Rs, Ts, Ws, Mon, Log) :- integer(A?) |
    one(Rs?, slot(Y), Rs1), relay_1(A?, 'Request?', E, Y?, Mon?, Log?), asked(A?, As?, Rs1?, Ts?, Ws?, Mon?, Log?).
asked(A, [ask('Approval', approval_w(E))|As], Rs, Ts, Ws, Mon, Log) :- integer(A?) |
    %(tick)s, relay_2(A?, 'Approval', E?, Y, Mon?, Log?), say(G?, Y?, Ws?, Ws1), asked(A?, As?, Rs?, Ts1?, Ws1?, Mon?, Log?).
asked(_, [], _, _, _, _, _).
%% one(Rs?, S?, Rs1): the first of the requests Rs put in the slot S, which stays empty where there is none.
procedure one(Stream(Request)?, Slot(Request)?, Stream(Request)).
one([R|Rs], S, Rs?) :- fill(S?, R?).
one([], _, []).
procedure tick(Stream(Constant)?, Constant, Stream(Constant)).
tick([T|Ts], T?, Ts?).
tick([], answer, []).

%% The recorded answers of an agent to each act that it refused once or more, and say(G?, E?, Ws?, Ws1): the approval E answered at G by the answers Ws, Ws1 those that remain.
Act      ::= %(act)s.
Answered ::= answered(Act, List(YesNo)).
procedure recorded(Integer?, List(Answered)).
%(recorded)s
procedure say(Constant?, Approval?, List(Answered)?, List(Answered)).
%(say)s
procedure given(Constant?, YesNo?, YesNo).
given(answer, Y, Y?).
procedure reply(Act?, List(Answered)?, YesNo, List(Answered)).
reply(X, [answered(Z, Ys)|Ws], Y?, [answered(Z?, Ys1?)|Ws?]) :- X? =?= Z? | next(Ys?, Y, Ys1).
reply(X, [answered(Z, Ys)|Ws], Y?, [answered(Z?, Ys?)|Ws1?]) :- X? =?\\= Z? | reply(X?, Ws?, Y, Ws1).
reply(_, [], yes, []).
procedure next(List(YesNo)?, YesNo, List(YesNo)).
next([Y], Y?, [Y?]) :- ground(Y?) | true.
next([Y, Z|Ys], Y?, [Z?|Ys?]).
next([], yes, []).

'''

def population(course,interface,printed,out,horizon,in_order):
    """Prints into the directory out the population of printed with the persons of the course, until
    horizon seconds; the number of its events."""
    events=[]; answers=collections.defaultdict(list)
    for t,a,ty,x in fields(course):
        if float(t)>horizon: continue
        if ty=='Request?': events.append(f'event({a}, request({quoted(x)}))')
        elif ty=='Approval':
            if in_order: events.append(f'event({a}, answer)')
            q,_,y=split_top(x[9:-1]); f,args=q[:q.index('(')],split_top(q[q.index('(')+1:-1])
            answers[int(a),f'{f}({quoted(args[{"hello":1,"attempt":3}[f]])})'].append(y)
    by=collections.defaultdict(list)
    for (a,act),ys in answers.items():
        if 'no' in ys: by[a].append(f'answered({act}, [{", ".join(ys)}])')
    qs=questions(interface)
    say=[]
    for f,args,at in qs:
        q=f"{f}({', '.join('X' if i==at else '_' for i in range(len(args)))})"
        say.append(f'say(G, approval({q}, _, Y?), Ws, Ws1?) :- reply({f}(X?), Ws?, Y1, Ws1), given(G?, Y1?, Y).')
    recorded=[f'recorded({a}, [{", ".join(ws)}]).' for a,ws in sorted(by.items())]
    # A last clause for the agents that refused nothing.
    recorded.append('recorded(_, []) :- otherwise | true.' if recorded else 'recorded(_, []).')
    text=PERSONS%{'events':',\n  '.join(events),'rate':len(events)/horizon,'act':' ; '.join(f'{f}({args[at]})' for f,args,at in qs),
        'recorded':'\n'.join(recorded),'say':'\n'.join(say),'tick':'tick(Ts?, G, Ts1)' if in_order else 'G = answer, Ts1 = Ts?'}
    s=open(f'{printed}/population.glp').read()
    def cut(s,begin,end,new):
        i=s.find(begin); j=s.find(end,i)
        if i<0 or j<0: sys.exit(f'replay.py: {printed}/population.glp has no "{begin if i<0 else end}"')
        return s[:i]+new+s[j:]
    s=cut(s,'%% The person process (','%% The relay of an interactive type','')
    s=cut(s,'cva_agents(B, Ks, Mon, Log,','procedure(X) seats(',
      'cva_agents(B, Ks, Mon, Log, Keys?, Seats?) :- persons(B?, Ks?, _, Ps, _), script(Es), chain(Es?, Mon?, Log?, Out), seats(1, Ps?, Out?, Mon?, Log?, Keys, Seats).\n')
    s=cut(s,'procedure(X) seats(',"%% An agent of the population's draw",text)
    os.makedirs(out,exist_ok=True); open(f'{out}/population.glp','w').write(s)
    shutil.copyfile(f'{printed}/profiles.glp',f'{out}/profiles.glp')
    return len(events)

def main():
    a=sys.argv[1:]
    if len(a)==2 and a[0]=='--course': print('\n'.join(course(a[1]))); return 0
    if len(a)!=6 or a[5] not in ('in-order','at-once'): print(__doc__,file=sys.stderr); return 2
    print(population(*a[:4],float(a[4]),a[5]=='in-order'),'events'); return 0

if __name__=='__main__': sys.exit(main())
