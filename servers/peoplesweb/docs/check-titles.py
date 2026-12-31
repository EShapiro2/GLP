"""Compares the title of each paper that /next lists with the first page of its PDF there.

Run: python3 -I servers/peoplesweb/docs/check-titles.py [site], with pdftotext.  It takes a few seconds.
A line DIFF is a title of tools/papers.py that the paper no longer has: correct tools/papers.py and tools/directories.py.
TGLP is listed by its arXiv title, which its PDF does not have."""
import json, re, subprocess, sys, unicodedata, urllib.request
from concurrent.futures import ThreadPoolExecutor

SITE = sys.argv[1] if len(sys.argv) > 1 else 'https://peoplesweb.org/next/'
ARXIV_TITLE = {'TGLP'}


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


def first_page(p):
    return subprocess.run(['pdftotext', '-l', '1', '-', '-'], input=get(f'papers/{p}.pdf'), capture_output=True, check=True).stdout.decode()


state = json.loads(get('papers/state.json'))
data = get('data.js').decode()
listed = pairs(json.JSONDecoder().raw_decode(data[data.index('{'):])[0], {})
bad = 0
names = sorted(set(listed) & set(state))
with ThreadPoolExecutor(8) as ex:
    for p, page in zip(names, ex.map(first_page, names)):
        for t in sorted(listed[p]):
            if plain(t) not in plain(page) and p not in ARXIV_TITLE:
                bad += 1
                print('DIFF', p, '|', t, '| PDF:', ' '.join(page.split())[:120])
for p in sorted(p for p in state if 'failing' in state[p]):
    bad += 1
    print('FAILING', p, state[p])
print(len(names), 'papers compared,', bad, 'faults')
sys.exit(1 if bad else 0)
