#!/usr/bin/env python3
"""try-apps.py URL [NAME ...] --- tries the live apps of a server, bin/server.dart: starts each, has its four persons undertake the contract, then for some steps answers yes to an open question or presses a button, one not yet pressed where there is one, with values by the types of its fields.
Prints a line an app: its state, the seconds of its start, the acts pressed and taken, the longest act, and what went wrong.  URL is the server's; the names are those of the worlds, as digital-friendship."""
import hashlib, json, random, sys, time, urllib.request as U
PERSONS = ['alice', 'bob', 'carol', 'dave']
T = lambda f, *a: {'f': f, 'a': list(a)}


class App:
    def __init__(self, url, c):
        self.b, self.v, self.longest = f'{url}/api/{c}/', -1, 0

    def post(self, op, body=None):
        U.urlopen(U.Request(self.b + op, data=json.dumps(body or {}).encode(), method='POST'), timeout=60).read()

    def ready(self, limit=600):
        t = time.time()
        while time.time() - t < limit:
            self.s = json.load(U.urlopen(f'{self.b}state?since={self.v}', timeout=60))
            self.v = self.s['version']
            if self.s['status'] not in ('starting', 'working'):
                break
        return time.time() - t

    def do(self, p, v):
        self.post('act', {'person': p, 'value': v})
        self.longest = max(self.longest, self.ready(130))

    def screen(self, p):
        x = self.s['persons'][p].get('screen')
        return x and x['a']


def value(app, p, scr, f, n):
    name, frm, ty = f['a']
    others = [q for q in app.s['agents'] if q != p]
    if frm in ('met', 'agent'):
        return random.choice([q for q in others if q in PERSONS] if ty == 'person' or random.random() < .5 else others)
    if frm == 'created':
        return f'{ty} {n}'
    if ty == 'motion':
        ms = scr[7]
        if not ms:
            return None
        m = random.choice(ms)['a']
        vs = [(value(app, p, scr, g, n), g['a'][1]) for g in m[2] if g['a'][1] != 'key_pair']
        if any(v is None for v, _ in vs):
            return None
        return T(m[0], *[hashlib.sha256(v.encode()).hexdigest() if o == 'agent' else v for v, o in vs]) if vs else m[0]
    if ty.endswith('date'):
        return int(time.time() // 86400) + 30
    if ty in ('number', 'bid'):
        return random.randint(1, 5)
    if ty == 'bylaws':
        return T('bylaws', 'our purpose', T('rule', 'other', 'officer', 'any'), *['none'] * 15)
    return f'{ty} {n}'


def attempt(url, c, steps):
    app, did, pressed = App(url, c), set(), 0
    start = app.ready()
    if app.s['status'] != 'ready':
        return f"{c}: {app.s['status'][:300]}"
    for p in PERSONS:
        app.do(p, 'undertakes')
    answered, titles = 0, set()
    for n in range(steps):
        if app.s['status'] != 'ready':
            break
        q = next(((p, app.screen(p)[6][0]) for p in PERSONS if app.screen(p) and app.screen(p)[6]), None)
        if q:
            app.do(q[0], T('answers', q[1]['a'][0], 'yes')); answered += 1
            continue
        bs = [(p, b) for p in PERSONS if app.screen(p) for b in app.screen(p)[2]]
        titles |= {b['a'][2] for _, b in bs}
        if not bs:
            break
        new = [x for x in bs if x[1]['a'][2] not in did]
        p, b = random.choice(new or bs)
        did.add(b['a'][2])
        vs = [value(app, p, app.screen(p), f, n) for f in b['a'][4] if f['a'][1] != 'key_pair']
        if None in vs:
            continue
        app.do(p, T('presses', b['a'][1], [x['a'][1] for x in b['a'][3]], vs)); pressed += 1
    rows = sum(len(r['a'][1]) for p in PERSONS if app.screen(p) for r in app.screen(p)[1])
    return f"{c}: {app.s['status']}; start {start:.0f} s; pressed {pressed}, answered {answered}, buttons seen {len(titles)}, agents {len(app.s['agents'])}, atoms {rows}; longest act {app.longest:.1f} s"


if __name__ == '__main__':
    random.seed(1)
    url = sys.argv[1].rstrip('/')
    for c in sys.argv[2:]:
        try:
            print(attempt(url, c, 30), flush=True)
        except Exception as e:
            print(f'{c}: {type(e).__name__} {e}', flush=True)
