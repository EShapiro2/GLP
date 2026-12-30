"""onesum.py --- an act pays one agent the coins of a kind in one effect, their sum (the Calculus, Definition Well-formed implication, W3,
by file 106 of Maths #51: the head has no two atoms of a counted predicate at one agent with a common instance).

Five contracts of GO release the two locked sums, the Sum and the Total, to one agent by two effects.  In them the act
releases 'Pot of the Sum and Total Gov-coins locked', with Pot their sum.  It goes when the files of GO have it
(Calculus T32, 2026-12-29)."""
import re

TWO = re.compile(r'(?:,| and) ([a-z]) holds n c-coins and \1 holds m c-coins\.$')
ACT = re.compile(r'((?:releasing to (?:Bob|Alice)|taking back|release without fee to the (?:customer Alice|provider Bob) of|release as her fee of|release in full of)) the Sum and Total Gov-coins locked')
SUM = 'sees that Sum plus Total is Pot'


def phrase(l):
    """An act phrase and its effects, with one effect p in place of two, n and m."""
    if not (l.startswith('After ') and TWO.search(l)):
        return l
    head, sep, rest = l.partition(': ')
    if head.count('the n and m c-coins locked') != 1 or re.search(r'(?<![A-Za-z])p(?![A-Za-z])', l):
        raise SystemExit('onesum.py: %s' % l)
    return head.replace('the n and m c-coins locked', 'p of the n and m c-coins locked') + sep + TWO.sub(r' and \1 holds p c-coins.', rest)


def clause(l):
    """The sentences of a clause: each act of ACT releases Pot, and has the condition that Pot is the sum."""
    out = []
    for s in re.split(r'(?<=\.) (?=[A-Z])', l):
        if ACT.search(s):
            s = ACT.sub(r'\1 Pot of the Sum and Total Gov-coins locked', s)
            if SUM not in s:
                who = re.search(r': ([A-Z][a-z]+) may ', s).group(1)
                h, sep, k = s.partition(', provided ')
                k = '%s %s%s' % (who, SUM, '.' if not sep else (', ' if ' and ' in k or ', ' in k else ' and ') + k)
                s = (h if sep else h[:-1]) + ', provided ' + k
        out.append(s)
    return ' '.join(out)


def text(t):
    if not any(l.startswith('After ') and TWO.search(l) for l in t.split('\n')):
        return t
    return '\n'.join(clause(l) if re.match(r'\d+\. ', l) else phrase(l) for l in t.split('\n'))
