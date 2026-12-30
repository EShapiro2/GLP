"""joined-2026-12-30.py --- Mesh Leaving act by act in random small worlds, on the printed schemas of a record of Mesh Feeds.

usage: python3 joined-2026-12-30.py <mesh-acts of pull request 270> <record of Mesh Feeds> <worlds> [first seed]

A world has 5 to 10 persons and the author.  Persons follow and stop following by will, at random among the acts no person
wills.  They add and remove no Dave-pointer by will and lose no phone.  After each act no person wills, the script tests:
(1) two persons whom Dave-links joined before the act are still joined, unless one has no Dave-link after it;
(2) no follower with a Dave-link is cut off: Dave-links join her to a friend of the author.
At rest it tests: (3) no person who left, follows no more and is no friend of the author has a Dave-link, unless
Dave-links join her to no follower.
GFF T12, 2026-12-30.  It takes the acts as worlds-2026-12-28.py does."""
import sys, random, collections
MODEL, RECORD, WORLDS = sys.argv[1], sys.argv[2], int(sys.argv[3]); FIRST = int(sys.argv[4]) if len(sys.argv) > 4 else 0
sys.path.insert(0, MODEL)
import mesh_acts as M
S = {s.name: s for s in M.load_schemas(RECORD)}
AUTO = [s for s in S.values() if not s.guarded and not s.name.startswith('deliver')]
D = 'dave'
def ok(st, sc, b): return M.distinct_ok(sc, b) and not any(M.part_fails(st, sc, r, b) for r in list(sc.parts))
def possible(st, persons): return [(s, b) for s in AUTO for x in persons for b in M.candidates(st, s, x) if b.get('Dave') == D and ok(st, s, b)]
def links(st, x): return [t[0] for t in st.tuples(x, 'pointer') if t[1] == D and t[0] != D and st.has(t[0], 'pointer', (x, D))]
def joined(st, persons):
    comp = {}
    for x in persons:
        if x in comp: continue
        comp[x] = x; todo = [x]
        while todo:
            for z in links(st, todo.pop()):
                if z not in comp: comp[z] = x; todo.append(z)
    return comp
acts = collections.Counter(); broke = collections.Counter(); cut = collections.Counter(); rest = alone = 0; most = 0; example = {}
for seed in range(FIRST, FIRST + WORLDS):
    r = random.Random(seed); persons = [f'p{i}' for i in range(r.randint(5, 10))]; st = M.State()
    for x in persons + [D]: st.add(x, 'identity', ()), st.add(x, 'person', ())
    p, q = r.uniform(.3, 1), r.uniform(.1, .6)
    def bef(a, b):
        for x, y in ((a, b), (b, a)): st.add(x, 'knows', (y,)), st.add(x, 'friend', (y,)), st.add(x, 'pointer', (y, y))
    for i, a in enumerate(persons):
        for b in persons[:i]:
            if r.random() < p: bef(a, b)
        if i == 0 or r.random() < q: bef(a, D)
        st.add(a, 'knows', (D,))
    hist = []
    def step(c):
        global most
        s, b = r.choice(c); before = joined(st, persons); M.apply(st, s, b); after = joined(st, persons); acts[s.name] += 1
        hist.append((s.name, {k: v for k, v in b.items() if k != 'Dave'}))
        lk = {x: links(st, x) for x in persons}; most = max(most, max(map(len, lk.values())))
        if any(before[x] == before[y] and after[x] != after[y] and lk[x] and lk[y] for x in persons for y in persons):
            broke[s.name] += 1; example.setdefault('broke ' + s.name, (seed, hist[-6:]))
        roots = {after[x] for x in persons if st.has(x, 'friend', (D,))}
        if any(lk[x] and st.has(x, 'follows', (D,)) and after[x] not in roots for x in persons):
            cut[s.name] += 1; example.setdefault('cut ' + s.name, (seed, hist[-12:]))
    for _ in range(14 * len(persons)):
        x = r.choice(persons)
        if st.has(x, 'follows', (D,)):
            if r.random() < .5: M.apply(st, S['unfollow'], {'Alice': x, 'Dave': D}); hist.append(('unfollow', x))
        else:
            bs = [b for y in persons + [D] for b in [{'Alice': x, 'Bob': y, 'Dave': D}] if y != x and ok(st, S['follow'], b)]
            if bs: M.apply(st, S['follow'], r.choice(bs)); hist.append(('follow', x))
        for _ in range(r.randint(0, 5)):
            c = possible(st, persons)
            if c: step(c)
    for _ in range(5000):
        c = possible(st, persons)
        if not c: break
        step(c)
    else: raise SystemExit(f'world {seed} did not come to rest')
    comp = joined(st, persons); live = {comp[x] for x in persons if st.has(x, 'follows', (D,))}
    stay = [comp[x] in live for x in persons if st.has(x, 'left', (D,)) and not st.has(x, 'follows', (D,)) and not st.has(x, 'friend', (D,)) and links(st, x)]
    rest += any(stay); alone += bool(stay) and not any(stay)
print(WORLDS, 'worlds,', sum(acts.values()), 'acts:', dict(acts))
print('(1) acts that parted two persons who keep a link:', dict(broke) or 0)
print('(2) acts after which a follower with a link is cut off:', dict(cut) or 0)
print('(3) worlds at rest where one who left, no friend of the author, has a link: joined to a follower', rest, ', to none', alone, '; most Dave-links of a person:', most)
for k, v in example.items(): print('example,', k, v)
