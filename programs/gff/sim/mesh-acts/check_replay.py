#!/usr/bin/env python3
"""Checks gff_replay against gff_run on the same instance (16.12.2026): every design's fault-free post gives the same
hops as gff_run's first post, the mesh rebuilt from the replayed acts equals the mesh gff_run delivers over, and the
pointers rebuilt from Feeds' replayed formation are the overlay gff_run delivers over.
usage: check_replay.py BASE.json MESH.json GFF_RUN.json   (gff_replay --part base / --part mesh --scenario none)"""
import json, sys
B = json.load(open(sys.argv[1])); M = json.load(open(sys.argv[2])); G = json.load(open(sys.argv[3]))
a = B['meta']['author']; fol = B['followers']; ok = True
designs = B['designs'] + [M['design']]
for d in designs:
    p = d['posts']['0']; frm = p['from']; arr = p['arr']
    def hop(v):
        h = 0
        while v != a: v = frm[v]; h += 1
        return h
    mine = [hop(u) for u in fol if arr[u] >= 0]
    same = mine == G['designs'][d['name']]['hops'][:len(mine)]
    ok &= same
    print(f"{d['label']:32s} reached {len(mine)}/{len(fol)}  hops equal to gff_run's first post: {same}")
links = set(tuple(x) for x in M['initial_links'])
for t, act, parties, ls in M['events']:
    for h, pt, m in ls:
        (links.add if m else links.discard)((h, pt))
und = set(frozenset(e) for e in links if e[0] != e[1])
ov = set()
for key in ('down', 'lazy'):
    x = M['design'][key]
    for i in range(0, len(x), 2): ov.add(frozenset((x[i], x[i + 1])))
print('mesh links rebuilt from the acts:', len(und), ' in the overlay:', len(ov), ' same:', und == ov); ok &= und == ov
ptr = set((x, y) for t, x, y in B['feeds'])
f = B['designs'][0]['down']; fo = set((f[i + 1], f[i]) for i in range(0, len(f), 2))
print("Feeds' pointers rebuilt from its formation:", len(ptr), ' in the overlay:', len(fo), ' same:', ptr == fo); ok &= ptr == fo
for name, d in (('resilient_d2', 1), ('resilient_d3', 2), ('short_p50', 5)):
    p = set(ptr)
    for k, x, y, c in B['steps'][name]:
        if k == 1: p.add((x, y))
        if k == 3: p.discard((x, y)); p.add((x, c))
    f = B['designs'][d]['down']; fo = set((f[i + 1], f[i]) for i in range(0, len(f), 2))
    print(f"{name} pointers rebuilt from its steps:", len(p), ' in the overlay:', len(fo), ' same:', p == fo); ok &= p == fo
print('ALL OK' if ok else 'MISMATCH')
