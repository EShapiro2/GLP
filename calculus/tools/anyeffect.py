"""anyeffect.py --- an effect that ends each fact with any value in a place is 'no longer' with 'any' (the Calculus,
Section 2.1, by file 106 of Maths #51): 'no longer y holds any role in z' for 'y holds no role in z'.

It rewrites the effects of 'After f: E.' and of a phrase of effects 's: S.'.  The names of such a phrase stay, as in
'Bob is a member of no group of Alice'.  It goes when the owners' files have the form (Calculus T32, 2026-12-29)."""
import re

NO = re.compile(r"(?<![A-Za-z])no (?=one(?:'s)?(?![A-Za-z])|(?:number|role|group|bylaws)(?![A-Za-z]))")
LINE = re.compile(r"^(After .+?|(?:[a-z]|the earlier) [^:=]*?): (.+)\.$")
PARTS = re.compile(r"(, | and )(?=(?:no longer |not )?[a-z] )")


def fact(s):
    if not NO.search(s) or s.startswith('no longer '):
        return s
    return 'no longer ' + re.sub(r"any one(?='s|(?![A-Za-z]))", 'any', NO.sub('any ', s))


def text(t):
    out = []
    for l in t.split('\n'):
        m = LINE.match(l)
        if m and NO.search(m.group(2)):
            l = m.group(1) + ': ' + ''.join(x if i % 2 else fact(x) for i, x in enumerate(PARTS.split(m.group(2)))) + '.'
        out.append(l)
    return '\n'.join(out)
