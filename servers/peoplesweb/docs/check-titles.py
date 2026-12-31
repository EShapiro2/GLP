"""Compares the title and the authors of each paper that /next lists with the first page of its PDF there, and its authors with those that the pages of the spheres give.

Run: python3 -I servers/peoplesweb/docs/check-titles.py [site], with pdftotext.  It takes a few seconds.
A line AUTHORS is a paper whose authors on the site are not those of its PDF: correct tools/papers.py.  A paper on arXiv has the authors that arXiv gives.
A line DIFF is a title of tools/papers.py that the paper no longer has: correct tools/papers.py and tools/directories.py.
TGLP is listed by its arXiv title, which its PDF does not have."""
import json, re, subprocess, sys, unicodedata, urllib.error, urllib.request
from concurrent.futures import ThreadPoolExecutor

SITE = sys.argv[1] if len(sys.argv) > 1 else 'https://peoplesweb.org/next/'
ARXIV_TITLE = {'TGLP'}
# By Anonymous on the site, and its PDF names its author: it stays so until Udi answers, after 2027-01-04 (the coordinator, 2026-12-31 11:57 UTC).
WAITS = {'GAI'}


def get(path):
    return urllib.request.urlopen(SITE + path, timeout=40).read()


def plain(s):
    return re.sub(r'[^a-z0-9]', '', unicodedata.normalize('NFKD', s).lower())


def pairs(x, out):
    if isinstance(x, dict):
        for v in x.values():
            m = re.search(r'papers/([^/]+)\.pdf$', v) if isinstance(v, str) else None
            if m and isinstance(x.get('title'), str):
                out.setdefault(m.group(1), set()).add(x['title'])
    for v in x.values() if isinstance(x, dict) else x if isinstance(x, list) else ():
        pairs(v, out)
    return out


def authors(x, out):
    if isinstance(x, dict):
        if isinstance(x.get('title'), str) and isinstance(x.get('authors'), str) and x['title']:
            out.setdefault(x['title'], {}).setdefault(x['authors'], x)
    for v in x.values() if isinstance(x, dict) else x if isinstance(x, list) else ():
        authors(v, out)
    return out


def first_page(p):
    return subprocess.run(['pdftotext', '-l', '1', '-', '-'], input=get(f'papers/{p}.pdf'), capture_output=True, check=True).stdout.decode()


state = json.loads(get('papers/state.json'))
def load(path):
    data = get(path + 'data.js').decode()
    return json.JSONDecoder().raw_decode(data[data.index('{'):])[0]


site = load('')
listed, by = pairs(site, {}), authors(site, {})
for sphere in 'childhood/', 'villagers/':
    try:
        authors(load(sphere), by)
    except (urllib.error.HTTPError, ValueError):
        print(sphere, 'is not on the site')
bad = 0
names = sorted(set(listed) & set(state))
with ThreadPoolExecutor(8) as ex:
    for p, page in zip(names, ex.map(first_page, names)):
        for t in sorted(listed[p]):
            if plain(t) not in plain(page) and p not in ARXIV_TITLE:
                bad += 1
                print('DIFF', p, '|', t, '| PDF:', ' '.join(page.split())[:120])
            for a, v in by.get(t, {}).items():
                hidden = re.search(r'anonymous (author|submission|institution|affiliation)', page, re.I)
                named = a not in ('', 'Anonymous')
                if 'arxiv' in v or p in WAITS:
                    continue
                if (named and hidden) or (named and any(plain(n.split()[-1]) not in plain(page) for n in re.split(r', | and ', a))) or (not named and re.search(r'^\W*(ehud|nimrod|idit)\b', page[:600], re.I | re.M)):
                    bad += 1
                    print('AUTHORS', p, '|', a or 'none', '| PDF:', ' '.join(page.split())[:160])
for t, a in by.items():
    if len(a) > 1:
        bad += 1
        print('AUTHORS', t, '| two pages differ:', ' | '.join(x or 'none' for x in a))
for p in sorted(p for p in state if 'failing' in state[p]):
    bad += 1
    print('FAILING', p, state[p])
print(len(names), 'papers compared,', bad, 'faults')
sys.exit(1 if bad else 0)
