#!/usr/bin/env python3
"""requests.py [NAME] --- the requests of the persons in the play NAME, village if there is none, and the acts that were taken by them (CSSN, Section 4.6).
From the root of a clone: python3 -I programs/cssn/scenes/requests.py
A request is a button that a person presses in NAME.scene, by press or press_as.  An act that was taken is a line of NAME.seen, and children.term has its title.
Two acts with one head have one volition, and the app writes the first of them: Leave for Child leave, Remove for Child remove, and Child post for Child post own.
The acts that no person requests, as those by which a machine delivers a post, are not counted.  Exit 1 if a request has no act."""
import re, sys
from collections import Counter
from pathlib import Path
here = Path(__file__).resolve().parent
name = sys.argv[1] if len(sys.argv) > 1 else 'village'
one = {'Child leave': 'Leave', 'Child remove': 'Remove', 'Child post own': 'Child post'}
term = (here.parents[1] / 'tests/vglp/cvgi/children.term').read_text(encoding='utf-8')
title = {n: t for n, t in re.findall(r"act\(\d+,'([a-z_0-9]+)','([^']+)'", term)}
asked, agents = Counter(), 0
for a in re.split(r'actor\(', (here / (name + '.scene')).read_text(encoding='utf-8'))[1:]:
    p = re.findall(r"press(?:_as)?\('([^']+)'", a)
    agents += 1
    asked.update(one.get(t, t) for t in p)
    print(a.split(',')[0] + ':', len(p), 'requests:', ', '.join(p))
taken = Counter(title.get(re.sub(r'_case_\d+$', '', n)) for n in re.findall(r'^committed\(\w+, ([a-z_0-9]+)\(', (here / (name + '.seen')).read_text(encoding='utf-8'), re.M))
for t in sorted(asked):
    print(t + ':', asked[t], 'requested,', taken[t], 'taken')
print(agents, 'agents,', sum(asked.values()), 'requests,', sum(taken[t] for t in asked), 'acts taken by them')
sys.exit(asked != Counter({t: taken[t] for t in asked}))
