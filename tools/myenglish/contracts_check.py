#!/usr/bin/env python3
"""contracts_check.py --- the text check, check.py --clause, on the text of every contract that its owner adopted.

    python3 -I tools/myenglish/contracts_check.py            exits 1 if a contract has more failures than contracts-known.tsv
                                                             gives it, or fewer: the list may only get shorter
    python3 -I tools/myenglish/contracts_check.py --list     prints each failure
    python3 -I tools/myenglish/contracts_check.py --write    writes contracts-known.tsv, a line "path<TAB>failures"

The text of a contract is what stands in programs/<dir>/NAME.txt between the lines that begin with % and the line
"Logic pragmas".  A change to it needs Udi's yes, so a contract in the list waits for its owner (GFF T11, 2026-12-29
14:16 UTC, item 5).
"""
import glob, os, sys
HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import check as C
ROOT = os.path.dirname(os.path.dirname(HERE))
KNOWN = os.path.join(HERE, 'contracts-known.tsv')


def text_of(path):
    """The contract's text, each line before it blank, so that the lines keep their numbers; None if not adopted."""
    ls = open(path, encoding='utf-8').read().split('\n')
    if 'Logic pragmas' not in ls:
        return None
    i = next(i for i, l in enumerate(ls) if not l.startswith('%'))
    return '\n'.join([''] * i + ls[i:ls.index('Logic pragmas')])


def main(argv):
    fails, checks = C.read_claudese(C.CLAUDESE)
    fails += C.read_insistence(C.GUIDE)
    fails += C.read_register(C.REGISTER)
    fails += C.read_guide_bans(C.GUIDE)
    wrongs = C.read_guide(C.GUIDE)
    C.load_rights(wrongs)
    found, n = {}, 0
    for p in sorted(glob.glob(os.path.join(ROOT, 'programs', '**', '*.txt'), recursive=True)):
        t = text_of(p)
        if t is None:
            continue
        n += 1
        of = set(list(C.check(t, 'clause', fails, checks)[0]) + C.close_matches(t, wrongs))
        if of:
            found[os.path.relpath(p, ROOT)] = sorted(of)
    if '--write' in argv:
        with open(KNOWN, 'w', encoding='utf-8') as f:
            f.write(''.join('%s\t%d\n' % (p, len(of)) for p, of in sorted(found.items())))
    if '--list' in argv:
        for p, of in sorted(found.items()):
            for no, kind, what, alt in of:
                print('%s:%d: %s: "%s"%s' % (p, no, kind, what, (' --- My English: ' + alt) if alt else ''))
    known = {}
    if os.path.exists(KNOWN):
        known = {p: int(k) for p, k in (l.split('\t') for l in open(KNOWN, encoding='utf-8').read().split('\n') if l)}
    bad = 0
    for p in sorted(set(found) | set(known)):
        have, want = len(found.get(p, [])), known.get(p, 0)
        if have != want:
            bad += 1
            print('%s: %d failures, contracts-known.tsv has %d%s' % (p, have, want, '' if have > want else ': shorten the list'))
    print('%d contracts, %d with failures, %d not as in contracts-known.tsv' % (n, len(found), bad))
    return 1 if bad or not n else 0


if __name__ == '__main__':
    sys.exit(main(sys.argv))
