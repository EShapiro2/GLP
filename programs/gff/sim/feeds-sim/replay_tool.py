#!/usr/bin/env python3
"""The replay viewer's runs (16.12.2026).  This script simulates nothing: it starts the Rust programs (gff_run
--calibrate for half demand, gff_replay for the runs) and serves the page.

    python3 replay_tool.py build [--out replay] [--sizes 196,484,2025] [--families ws,ba,expander,kleinberg,grid]
                                 [--contracts v7] [--designs all] [--scenarios all] [--jobs 6]
        writes OUT/data/<key>.js for each combination and OUT/data/manifest.js, which the page reads when it is
        opened from the disk (no server): only what was built can be shown then.
    python3 replay_tool.py serve [--out replay] [--port 8790]
        serves the page at http://127.0.0.1:PORT; any family, number of agents, contract and scenario is then made
        on demand (a few seconds at 10,000 agents) and kept in OUT/data.

A replay is two files: the base (the graph, the followers, Feeds, Resilient, Backchannel and Short Feeds, their
posts) and the mesh part (one Mesh Feeds version under one scenario) or, for a pointer contract under a scenario
(17.12.2026), its pointer part (gff_replay --part pointer --design D: feeds-sim's scenarios.rs).  Every family is drawn with graph seed 1 and
half the agents following: the cascade's pmille closest to a share of 0.5 (gff_run --calibrate), kept in
OUT/data/pmille.json.  The grid families take the square nearest the number of agents asked for.
"""
import argparse
import http.server
import json
import math
import os
import subprocess
import sys
import threading
import urllib.parse
from concurrent.futures import ThreadPoolExecutor

HERE = os.path.dirname(os.path.abspath(__file__))
BIN = os.path.join(HERE, 'target', 'release')
# the Mesh Feeds record that ../record.sh prints from programs/gff; 'v7' is its key in the page
RECORD = os.environ.get('GFF_RECORD', os.path.join(HERE, '..', 'records', 'Mesh-Feeds'))
FAMILIES = ['ws', 'ba', 'expander', 'kleinberg', 'grid']
CONTRACTS = ['v7']
DESIGNS = ['feeds', 'resilient_d2', 'resilient_d3', 'backchannel_d2', 'backchannel_d3', 'short_p50']
# key -> gff_replay's --scenario
SCENARIOS = {
    'none': 'none',
    'cf30': 'crash-forming:0.3,0.5',
    'c30': 'crash:0.3',
    'c30d': 'crash:0.3:drop',
    'unf': 'churn:graceful:1',
    'lost': 'churn:vanish:1',
    'lostd': 'churn:vanish:1:drop',
}
LOCK = threading.Lock()
BUSY = {}


def fam_args(family, n):
    side = int(round(math.sqrt(n)))
    return {'ws': ['--n', str(n), '--k', '6', '--beta', '0.1'],
            'ba': ['--n', str(n), '--m', '3'],
            'expander': ['--n', str(n), '--d', '3'],
            'kleinberg': ['--rows', str(side), '--cols', str(side), '--q', '1'],
            'grid': ['--rows', str(side), '--cols', str(side)]}[family]


def size_of(family, n):
    """The number of agents the family really has for a request of n."""
    if family in ('grid', 'kleinberg'):
        return int(round(math.sqrt(n))) ** 2
    return n


def pmille(out, family, n):
    path = os.path.join(out, 'data', 'pmille.json')
    with LOCK:
        cache = json.load(open(path)) if os.path.exists(path) else {}
    key = f'{family}-{n}'
    if key not in cache:
        r = subprocess.run([os.path.join(BIN, 'gff_run'), '--calibrate', '--family', family] + fam_args(family, n)
                           + ['--gseed', '1', '--from', '1', '--to', '1000', '--json', '/dev/stdout'],
                           capture_output=True, text=True, check=True)
        p = json.loads(r.stdout)['pmille']
        with LOCK:
            cache = json.load(open(path)) if os.path.exists(path) else {}
            cache[key] = p
            json.dump(cache, open(path, 'w'), indent=1, sort_keys=True)
    return cache[key]


def key_of(part, family, n, contract=None, scenario=None):
    if part == 'base':
        return f'base-{family}-{n}'
    return f'{"mesh" if part == "mesh" else "ptr"}-{family}-{n}-{contract}-{scenario}'


def make(out, part, family, n, contract='v7', scenario='none'):
    """Writes the replay's file if it is not there; returns its path."""
    n = size_of(family, n)
    key = key_of(part, family, n, contract, scenario)
    path = os.path.join(out, 'data', key + '.js')
    if os.path.exists(path):
        return path
    with LOCK:
        lk = BUSY.setdefault(key, threading.Lock())
    with lk:
        if os.path.exists(path):
            return path
        cmd = [os.path.join(BIN, 'gff_replay'), '--part', part, '--family', family] + fam_args(family, n) + [
            '--gseed', '1', '--pmille', str(pmille(out, family, n))]
        if part == 'mesh':
            cmd += ['--record', RECORD, '--scenario', SCENARIOS[scenario]]
        elif part == 'pointer':
            cmd += ['--design', contract, '--scenario', SCENARIOS[scenario]]
        tmp = path + '.tmp'
        subprocess.run(cmd + ['--js', tmp, '--key', key], check=True, capture_output=True, text=True)
        os.replace(tmp, path)
    return path


def manifest(out):
    have = sorted(f[:-3] for f in os.listdir(os.path.join(out, 'data')) if f.endswith('.js') and f != 'manifest.js')
    text = 'window.REPLAY_MANIFEST = ' + json.dumps({'keys': have}) + ';\n'
    open(os.path.join(out, 'data', 'manifest.js'), 'w').write(text)
    return len(have)


def build(a):
    os.makedirs(os.path.join(a.out, 'data'), exist_ok=True)
    sizes = [int(x) for x in a.sizes.split(',')]
    fams = a.families.split(',')
    contracts = a.contracts.split(',')
    scens = list(SCENARIOS) if a.scenarios == 'all' else a.scenarios.split(',')
    for f in fams:  # calibrate first, one at a time (they share the cache file)
        for n in sizes:
            print(f'{f} {size_of(f, n)}: pmille {pmille(a.out, f, size_of(f, n))}', flush=True)
    jobs = [('base', f, n, None, None) for f in fams for n in sizes]
    jobs += [('mesh', f, n, c, s) for f in fams for n in sizes for c in contracts for s in scens]
    designs = DESIGNS if a.designs == 'all' else [d for d in a.designs.split(',') if d]
    jobs += [('pointer', f, n, d, s) for f in fams for n in sizes for d in designs for s in scens if s != 'none']
    with ThreadPoolExecutor(a.jobs) as ex:
        for p in ex.map(lambda j: make(a.out, j[0], j[1], j[2], j[3] or 'v7', j[4] or 'none'), jobs):
            print(os.path.basename(p), os.path.getsize(p) // 1024, 'KB', flush=True)
    print(manifest(a.out), 'replays in', os.path.join(a.out, 'data'))


class Handler(http.server.SimpleHTTPRequestHandler):
    out = None

    def __init__(self, *args, **kw):
        super().__init__(*args, directory=Handler.out, **kw)

    def log_message(self, *args):
        pass

    def do_GET(self):
        u = urllib.parse.urlparse(self.path)
        if u.path == '/api/ping':
            return self.reply(200, 'application/json', json.dumps({'ok': True, 'families': FAMILIES,
                                                                   'contracts': CONTRACTS, 'designs': DESIGNS,
                                                                   'scenarios': list(SCENARIOS)}))
        if u.path == '/api/replay':
            qs = {k: v[0] for k, v in urllib.parse.parse_qs(u.query).items()}
            try:
                part, family, n = qs['part'], qs['family'], int(qs['n'])
                assert part in ('base', 'mesh', 'pointer') and family in FAMILIES and 16 <= n <= 200000
                contract, scenario = qs.get('contract', 'v7'), qs.get('scenario', 'none')
                assert (contract in DESIGNS if part == 'pointer' else contract in CONTRACTS or part == 'base')
                assert scenario in SCENARIOS
                path = make(Handler.out, part, family, n, contract, scenario)
                body = open(path).read()
                # the page asked for this key; the file registers itself under the key it was made with
                return self.reply(200, 'application/javascript', body)
            except subprocess.CalledProcessError as e:
                msg = (e.stderr or '').strip().splitlines()[-1:] or ['gff_replay failed']
                return self.reply(500, 'application/javascript',
                                  f'window.REPLAY_ERROR = {json.dumps(msg[0])};')
            except Exception as e:
                return self.reply(400, 'application/javascript', f'window.REPLAY_ERROR = {json.dumps(str(e))};')
        return super().do_GET()

    def reply(self, code, ctype, body):
        b = body.encode()
        self.send_response(code)
        self.send_header('Content-Type', ctype)
        self.send_header('Content-Length', str(len(b)))
        self.send_header('Cache-Control', 'no-store')
        self.end_headers()
        self.wfile.write(b)


def serve(a):
    os.makedirs(os.path.join(a.out, 'data'), exist_ok=True)
    Handler.out = a.out
    srv = http.server.ThreadingHTTPServer(('127.0.0.1', a.port), Handler)
    print(f'replay viewer at http://127.0.0.1:{a.port}  (Ctrl-C to stop)', flush=True)
    srv.serve_forever()


def main():
    ap = argparse.ArgumentParser()
    sub = ap.add_subparsers(dest='cmd', required=True)
    b = sub.add_parser('build')
    b.add_argument('--out', default=os.path.join(HERE, 'replay'))
    b.add_argument('--sizes', default='196,484,2025')
    b.add_argument('--families', default=','.join(FAMILIES))
    b.add_argument('--contracts', default='v7')
    b.add_argument('--designs', default='all')
    b.add_argument('--scenarios', default='all')
    b.add_argument('--jobs', type=int, default=6)
    s = sub.add_parser('serve')
    s.add_argument('--out', default=os.path.join(HERE, 'replay'))
    s.add_argument('--port', type=int, default=8790)
    a = ap.parse_args()
    a.out = os.path.abspath(a.out)
    (build if a.cmd == 'build' else serve)(a)


if __name__ == '__main__':
    main()
