"""Random small worlds of Mesh Feeds, run to rest on the printed schemas of a record: every act is taken only if every
atom of its schema holds.

usage: python3 worlds.py <programs/gff/sim/mesh-acts of pull request 270> <record of Mesh Feeds> <worlds> [first seed]

A world has 5 to 10 persons and the author.  Persons follow, stop following, and add and remove Dave-pointers by will, in
random order among the acts no person wills; then the acts no person wills are taken in random order until none can be.
It prints the worlds that end with a request held, with a leaver who is no friend of the author's and has a link, and the
number of times an act of Leave took the last link of a friend of the author.  Then the state of the first known gap of
Section 4.5: the acts that can take the request.  GFF T10, 2026-12-27; GFF T11, 2026-12-28: each person knows the author.
"""
import random
import sys
MODEL, RECORD, WORLDS = sys.argv[1], sys.argv[2], int(sys.argv[3])
FIRST = int(sys.argv[4]) if len(sys.argv) > 4 else 0
sys.path.insert(0, MODEL)
import mesh_acts as M  # noqa: E402
S = {s.name: s for s in M.load_schemas(RECORD)}
AUTO = [s for s in S.values() if not s.guarded and not s.name.startswith('deliver')]
WILLED = [S[n] for n in ('follow', 'unfollow', 'labeled_point_friend', 'labeled_point_transitive',
                         'labeled_point_transitive_friend', 'labeled_unpoint')]
D = 'dave'


def ok(st, sc, b):
    return M.distinct_ok(sc, b) and not any(M.part_fails(st, sc, r, b) for r in list(sc.parts))


def bindings(st, sc, x, persons):
    """The bindings of an act x starts: those its own part gives, and each person for a variable it does not bind."""
    bs = M.candidates(st, sc, x)
    if bs:
        return [b for b in bs if ok(st, sc, b)]
    out = []
    base = [{sc.init: x, 'Dave': D}]
    for v in sc.vars:
        if v not in (sc.init, 'Dave'):
            base = [dict(b, **{v: y}) for b in base for y in persons + [D]]
    for b in base:
        if ok(st, sc, b):
            out.append(b)
    return out


def possible(st, persons):
    return [(s, b) for s in AUTO for x in persons for b in M.candidates(st, s, x) if ok(st, s, b)
            and b.get('Dave') == D]


def links(st, x):
    return [t[0] for t in st.tuples(x, 'pointer') if t[1] == D and st.has(t[0], 'pointer', (x, D))]


def befriend(st, a, b):
    for x, y in ((a, b), (b, a)):
        st.add(x, 'knows', (y,)), st.add(x, 'friend', (y,)), st.add(x, 'pointer', (y, y))


def world(seed):
    r = random.Random(seed)
    persons = [f'p{i}' for i in range(r.randint(5, 10))]
    st = M.State()
    for x in persons + [D]:
        st.add(x, 'identity', ()), st.add(x, 'person', ())
    p, q = r.uniform(0.3, 1), r.uniform(0.2, 0.9)
    for i, a in enumerate(persons):
        for b in persons[:i]:
            if r.random() < p:
                befriend(st, a, b)
        if i == 0 or r.random() < q:
            befriend(st, a, D)
        st.add(a, 'knows', (D,))      # each person knows the author, who may not know them: Follow requires it (W7 of the Calculus)
    lost = 0

    def take(s, b):
        nonlocal lost
        x = b.get('Alice')
        had = len(links(st, x)) if s.name.startswith('leave') else 0
        M.apply(st, s, b)
        if had and st.has(x, 'friend', (D,)) and not links(st, x):
            lost += 1
    for _ in range(8 * len(persons)):
        s = r.choice(WILLED + [WILLED[0]] * 4)
        bs = [b for b in bindings(st, s, r.choice(persons), persons) if b['Dave'] == D and D not in (b['Alice'],)]
        if bs:
            M.apply(st, s, r.choice(bs))
        for _ in range(r.randint(0, 4)):
            c = possible(st, persons)
            if c:
                take(*r.choice(c))
    for _ in range(5000):
        c = possible(st, persons)
        if not c:
            break
        take(*r.choice(c))
    else:
        raise SystemExit(f'world {seed} did not come to rest')
    held = any(t[1] == D for x in persons for t in st.tuples(x, 'asking'))
    left = any(st.has(x, 'left', (D,)) and not st.has(x, 'follows', (D,)) and not st.has(x, 'friend', (D,))
               and links(st, x) for x in persons)
    return held, left, lost


def gap():
    persons = ['alice', 'bob'] + [f'c{i}' for i in range(5)]
    st = M.State()
    for x in persons + [D]:
        st.add(x, 'identity', ()), st.add(x, 'person', ())
        for y in persons + [D]:
            st.add(x, 'knows', (y,))
    befriend(st, 'bob', D)
    st.add('alice', 'follows', (D,))
    for c in persons[2:]:
        for x in ('alice', 'bob'):
            st.add(x, 'pointer', (c, D)), st.add(c, 'pointer', (x, D))
    st.add('alice', 'asking', ('bob', D)), st.add('bob', 'link_request', ('alice', D, 0))
    return sorted({s.name for s, b in possible(st, persons) if 'alice' in b.values() and 'bob' in b.values()})


rs = [world(FIRST + i) for i in range(WORLDS)]
print(f'{WORLDS} worlds: a request held in {sum(x[0] for x in rs)}, a leaver with a link in {sum(x[1] for x in rs)}, '
      f'a friend of the author\'s last link taken by Leave {sum(x[2] for x in rs)} times')
print('the state of the first known gap: the acts that can take the request:', gap() or 'none')
