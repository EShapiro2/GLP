"""emph.py --- the two levels of emphasis of a clause as printed (style guide 36; Udi, 2026-11-28 23:20 and 23:21 UTC,
"yes"; Code #44, 23:29 UTC): the clause's title in bold italics ("Group."), the name of each of its acts in bold
("Create:"), the rest plain.

    clause_tex(body)   the TeX of a clause's body, after its mark, with the two levels put in

A title opens the body: a phrase up to its first full stop, of at most eight words, with no colon and no "may",
"will" or "must", followed by more text.  An act's name opens the body, follows the title or opens a sentence: words
up to a colon and a space, of at most eight words; "Groups:2" is a citation, its colon followed by a digit.
"""
import re

NAME = r"[A-Z][A-Za-z'’\-, ]{0,60}?"
ACT = re.compile(r"(^|(?<=\. ))(%s):(?= )" % NAME)
VERBS = re.compile(r"\b(may|will|must|shall)\b")


def _title(body):
    m = re.match(r"([A-Z][^.:{}\\]{0,80}?\.)(?= \S)", body)
    if m and len(m.group(1).split()) <= 8 and not VERBS.search(m.group(1)):
        return m.group(1)
    return None


def clause_tex(body):
    t = _title(body)
    pre, rest = "", body
    if t:
        pre, rest = r"\textbf{\textit{%s}}" % t, body[len(t):]
    rest = ACT.sub(lambda m: m.group(1) + (r"\textbf{%s:}" % m.group(2) if len(m.group(2).split()) <= 8 else m.group(2) + ":"), rest)
    if t:
        rest = re.sub(r"^ (%s):(?= )" % NAME, lambda m: r" \textbf{%s:}" % m.group(1), rest)
    return pre + rest
