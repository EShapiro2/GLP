#!/usr/bin/env python3
"""check.py --- test a text against organisation/claudese.md and organisation/writing-style-guide.md
before Udi sees it (Udi, 2026-11-20: "yes" to a check of every text before he sees it).

    python3 -I tools/myenglish/check.py --udi < message.txt      a message to Udi
    python3 -I tools/myenglish/check.py --paper FILE ...         a paper's text or a document
    python3 -I tools/myenglish/check.py --clause < clause.txt    a contract's clauses
    python3 -I tools/myenglish/check.py --mail < message.txt     a mail between sessions: the sources only
    python3 -I tools/myenglish/check.py --test                    the texts of tests.tsv

It reads the bans from the two files each time it runs, so it follows them as Coordination extends
them.  Each failure is printed with its line, what was found and, where the file gives one, the My
English to write instead.  It exits 1 on a failure and 0 on none.  A line starting "check:" names
something a program cannot decide, such as a ban that holds only in one sense of a word; it does not
fail the text, and the writer reads it and decides.

What it reads from the files:
  1. claudese.md: each entry is one line.  An entry whose banned text is a bare word or short phrase
     is a ban wherever it occurs; "X" in it stands for any word, and "(except in Y)" exempts Y.  An
     entry whose banned text carries a condition, "(of ...)", "(as in ...)", "--- with ...", is
     reported as a check.  Every quoted text of three words or more before "My English:" is a wrong
     text, failed wherever it occurs.
  2. writing-style-guide.md, section 41, "Wrong and Right": each block of lines "Wrong:", "Right:", "Why:"
     and "Source:" is a wrong text with its right text.  A text fails that holds the wrong text, or a
     passage of about its length whose words match it at 75% or more (difflib), the right text and the
     reason printed beside it.  This is the form in which Coordination adds a failure Udi points out.

  3. register.txt, beside this file: words the threads write and Udi has not written, learned from
     their texts against 1,315 sentences of his; each fails as listed.  "word (except in a term)" lets the word
     stand inside a term of a paper, as "simply (except in simply undertaken)", the Calculus's term.
  4. Usage: SYNTAX, below, is a list of sentence constructions, each a pattern over the words and
     their order, from claudese.md's Constructions and the texts Udi rejected: a text or a tool as
     the actor of a verb of will or speech, "not X but Y", a cleft, "X is no Y", a bare possessive
     as predicate, an elided verb, a fronted participle, a noun elided after a number ("two of a
     kind"), the same noun on both sides of a preposition ("its community for a community"), and
     the rest.  Each Claudese text Udi names is entered in tests.tsv and a construction is added or
     mended until --test passes; --test also reports which texts of rejected-coordination.md are not
     yet caught.  A wrong text of tests.tsv that is a Wrong text of section 41 must fail by a construction
     or by another entry, never by its own entry alone, or the test tests nothing; and a ban inside a Right
     text of section 41, word for word, does not fail it, Udi having approved that text.

What it tests besides (writing-style-guide.md, the section named):
  section 17's quoted hedges and insistences, from the file; hedges and apologies (8, 17); "users", hyperbole, "the author", "final" (1, 8, Talking to Udi);
  long sentences (2); in --paper, a definition of more than 140 words (12); in --paper and --clause, "I", "me", "my" (1, 5); in --udi, more than one
  sentence on a line, a dash or an arrow chain, more than one "Q:" (Talking to Udi; the project's
  instructions), an HTML tag such as <ins>, <del> or <u> (claude.md, Papers: marked text in the chat).
  In --udi and --mail, the sources (Udi, 2026-12-09 18:14 UTC: "NEVER WORK FROM MEMORY only from prime sources"):
  a text that says it is from memory or from its own knowledge fails; a text that states something of a work, an
  author, a law or a paper fails unless it names the source read, a path with its commit or a URL.  --mail runs
  only this, and bin/mail-send of the mail runs it on every mail.

A marked item (claude.md, Papers: "EVERY PROPOSED REVISION IS SHOWN TO UDI AS THE FULL ITEM, MARKED"): a line that
carries a mark, U+0332 after an inserted character or ~~deleted text~~, is the paper's or the contract's text and
not the writer's message.  It is tested as it will stand after the revision, the deleted text dropped and the
inserted text plain, so a ban inside inserted text fails and a ban inside deleted text does not.  In --udi it is
tested as a clause is: it is not counted in the message's sentences, and it is not a dense line (Currencies T26,
2026-12-13 21:16 UTC, through the coordinator: a message with one marked clause of two sentences failed as five
sentences).
"""
import difflib
import os
import re
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))
CLAUDESE = os.path.join(ROOT, 'organisation', 'claudese.md')
GUIDE = os.path.join(ROOT, 'organisation', 'writing-style-guide.md')
REGISTER = os.path.join(HERE, 'register.txt')
TESTS = os.path.join(HERE, 'tests.tsv')

QUOTE = re.compile(r'"([^"]+)"|“([^”]+)”')
FAILPAREN = re.compile(r'^\((?:use|write)\b|^\(["“]|^\(a word\b|^\([^)]*\bdoes not\b|^\([^)]*\bas the actor\)')
CONDITION = re.compile(r'^\s*\((of|as in|in the sense|for|with|a metaphor|use|write|meaning|and similar|a word|Udi)', re.I)

HEDGES = ['perhaps', 'maybe', 'possibly', 'arguably', 'presumably', 'it seems', 'seems to', 'appears to',
          'somewhat', 'fairly', 'rather', 'quite', 'probably', 'likely', 'i think', 'i believe', 'i guess',
          'sort of', 'kind of', 'basically', 'essentially', 'in a sense', 'to some extent',
          'more or less', 'if i understand', 'unfortunately', 'sorry', 'apologise', 'apologize', 'apologies',
          'even though', 'although still', 'while not']
WORDS = {
    'users': 'people, parties, agents or members (style guide, 1)',
    'user': 'a person, a party, an agent or a member (style guide, 1)',
    'revolutionary': 'state what it does (style guide, 1)',
    'disruption': 'state what it does (style guide, 1)',
    'game-changer': 'state what it does (style guide, 1)',
    'paradigm shift': 'state what it does (style guide, 1)',
    'web3': 'name the system (style guide, 1)',
    'trustless': 'name the system (style guide, 1)',
    'the author': 'the authors (style guide, 8)',
    'attacker': 'third party (style guide, 1)',
    'disc': 'repo; disc is on Udi\'s Mac (claudese.md)',
    'groundbreaking': 'state what it does (style guide, 10)',
    'minted': 'issued (the Calculus)',
    'minter': 'issuer (the Calculus)',
    'adversary': 'third party (style guide, 1)',
    'endpoints': 'the paper\'s word: friends (style guide, 21)',
    'data harvesting': 'surveillance capitalism (style guide, 1)',
    'final': 'draft, current version or revised (Talking to Udi)',
    'arial': 'Calibri (style guide, 8)',
}
FIRST_PERSON = ['i', 'me', 'my', 'mine', 'myself']


def norm(s):
    return re.sub(r'\s+', ' ', s.strip().lower())


def forms(w):
    """A word in its inflections, from whichever form the ban lists: differ, differs, differed, differing."""
    bases = {w}
    if w.endswith('ing') and len(w) > 5:
        bases |= {w[:-3], w[:-3] + 'e'}
    if w.endswith('ed') and len(w) > 4:
        bases |= {w[:-2], w[:-1]}
    if w.endswith('ies') and len(w) > 4:
        bases.add(w[:-3] + 'y')
    elif w.endswith('es') and len(w) > 4:
        bases |= {w[:-2], w[:-1]}
    elif w.endswith('s') and not w.endswith('ss') and len(w) > 4:
        bases.add(w[:-1])
    out = set()
    for b in bases:
        out |= {b, b + 's', b + 'es', b + 'ed', b + 'd', b + 'ing'}
        if b.endswith('e'):
            out |= {b[:-1] + 'ing', b[:-1] + 'ed'}
        if b.endswith('y'):
            out |= {b[:-1] + 'ies', b[:-1] + 'ied'}
    return '(?:' + '|'.join(re.escape(f) for f in sorted(out, key=len, reverse=True)) + ')'


def phrase_regex(p, every_word=False):
    """A banned phrase as a regex: words at word boundaries, X and Y for any word.  The last word is
    matched in its inflections; with every_word, every word of four letters or more is (a ban of
    claudese.md: "differs in kind" catches "differ in kind")."""
    words = norm(p).split(' ')
    parts = []
    for k, w in enumerate(words):
        if w in ('x', 'y'):
            parts.append(r"[\w'-]+")
        elif every_word and re.fullmatch(r'[a-z]{4,}', w):
            parts.append(forms(w))
        elif k == len(words) - 1 and re.fullmatch(r'[a-z]{4,}', w):
            # the last word in its inflections: leverage, leverages, leveraged, leveraging
            stem = w[:-1] if w.endswith('e') else w
            parts.append(re.escape(stem) + r'(?:' + ('e|es|ed|ing' if w.endswith('e') else 's|es|ed|ing|d|') + r')')
        else:
            parts.append(re.escape(w))
    return re.compile(r'(?<![\w-])' + r'\s+'.join(parts) + r'(?![\w-])', re.I)


def alt_of(line):
    m = re.search(r'My English:\s*(.*)', line)
    if not m:
        m2 = re.search(r'\((use|write) ([^)]*)\)', line)
        return m2.group(0).strip('()') if m2 else ''
    a = m.group(1)
    a = re.split(r' \(Udi, | \(reported', a)[0]
    return a[:240]


def bare(head):
    return re.fullmatch(r"[A-Za-z][A-Za-z' -]{0,40}", head) is not None and len(head.split()) <= 5


def read_claudese(path):
    fails, checks = [], []
    for raw in open(path, encoding='utf-8').read().split('\n'):
        line = raw.strip()
        if not line or line.startswith('#') or line.startswith('**'):
            continue
        alt = alt_of(line)
        before = line.split('My English:')[0]
        for m in QUOTE.finditer(before):
            q = (m.group(1) or m.group(2)).strip()
            if len(q.split()) >= 2 and not re.search(r'\bMy English\b', q):
                fails.append(('wrong text', q, phrase_regex_literal_words(q), None, alt))      # whole words: "read as" is not in "a thread asks"
        if line.startswith('🔴') or re.match(r'\d+\.', line):
            continue
        head = re.split(r'\s+---\s+My English:', line)[0]
        head = re.split(r'\s+---\s+', head)[0]
        rest = ''
        m = re.match(r'([^(—]*)(.*)', head)
        name, rest = m.group(1).strip(), m.group(2).strip()
        if '—' in head or ' -- ' in head:
            name = re.split(r'\s*—\s*', head)[0].strip()
            rest = 'condition'
        exempt = None
        em = re.match(r'\(except in ([^)]*)\)', rest)
        if em:
            exempt = em.group(1).strip()
            rest = ''
        names = [n.strip() for n in re.split(r',\s*| / ', name) if n.strip()]
        if not names or not all(bare(n) for n in names):
            continue
        for n in names:
            if len(n) < 3 and n.lower() not in ('i',):
                continue
            entry = ('Claudese', n, phrase_regex(n, every_word=True), exempt, alt or 'no alternative is listed: say plainly what is meant')
            # claudese.md's older form, restored 2026-11-28 (Udi, 22:45 UTC): "X (use Y)", "X (a word ...)", "X ("example"
            # ...)", "X (a field does not ask)", "X (with a definition ... as the actor)" are bans, the parenthesis the
            # alternative, the example or the sense in which the words are always Claudese; not conditions to check.
            if rest and FAILPAREN.search(rest):
                fails.append(entry)
                continue
            if rest and (CONDITION.match(rest) or rest == 'condition' or rest.startswith('(')):
                checks.append(entry + (rest[:120],))
            else:
                fails.append(entry)
    return fails, checks


def phrase_regex_literal(q):
    words = [re.escape(w) for w in norm(q).split(' ')]
    return re.compile(r'\s+'.join(words), re.I)


def load_rights(entries):
    """Section 41's Right texts of four words or more, as patterns, for approved_spans."""
    RIGHTS[:] = [phrase_regex_literal(e['Right']) for e in entries
                 if len(e.get('Right', '').split()) >= 4 and not e['Right'].startswith('(')]


def read_guide(path):
    """Section 41's blocks: lines beginning Wrong:, Right:, Why:, Source:, a blank line between blocks."""
    entries = []
    block = {}
    for l in open(path, encoding='utf-8').read().split('\n') + ['']:
        m = re.match(r'\s*[-*]?\s*(Wrong|Right|Why|Source):\s*(.*)', l)
        if m:
            block[m.group(1)] = m.group(2).strip().strip('"“”')
        elif not l.strip():
            if block.get('Wrong'):
                entries.append(block)
            block = {}
    return entries


def read_insistence(path):
    """Section 17's bans: the quoted texts of the first sentence of its "No hedge:" and "No insistence:"
    lines, each failed wherever it occurs."""
    text = open(path, encoding='utf-8').read()
    m = re.search(r'^## 17\..*?(?=^## )', text, re.M | re.S)
    out = []
    if not m:
        return out
    for l in m.group(0).split('\n'):
        h = re.match(r'\s*-\s*No (hedge|insistence):\s*(.*)', l)
        if not h:
            continue
        first = re.split(r'(?<=[.!?"”])\s{2,}|(?<=[.!?])\s+(?=[A-Z])', h.group(2))[0]
        for q in QUOTE.finditer(first):
            t = (q.group(1) or q.group(2)).strip().rstrip('.,')
            if t:
                out.append(('style guide 17, ' + h.group(1), t, phrase_regex_literal_words(t), None,
                            'state it directly (style guide, 17)'))
    return out


def read_guide_bans(path):
    """The style guide's bans: in a sentence with "never", "no", "not", "cut" or "banned", every quoted
    text after that word is a wrong text ("Write X, not Y": Y fails)."""
    out = []
    text = open(path, encoding='utf-8').read()
    text = text.split('## 41.')[0]
    for para in text.split('\n'):
        if para.lstrip().startswith(('Wrong:', 'Right:')):
            continue
        for sent in re.split(r'(?<=[.!?])\s+(?=[A-Z*"])', para):
            m = re.search(r'\b(never|NEVER|No|no|not|Not|Cut|cut|banned|Never)\b', sent)
            if not m:
                continue
            tail = re.split(r'\b(?:[Ww]rite|[Uu]se|but|instead|[Ss]ay|is|are|stands?)\b', sent[m.end():])[0]
            for q in QUOTE.finditer(tail):
                t = (q.group(1) or q.group(2)).strip().rstrip('.,')
                if 2 <= len(t.split()) <= 12 and not re.search(r'[()]', t):
                    out.append(('style guide', t, phrase_regex_literal_words(t), None, 'see writing-style-guide.md'))
    return out


def phrase_regex_literal_words(q):
    words = [re.escape(w) for w in norm(q).split(' ')]
    return re.compile(r'(?<![\w-])' + r'\s+'.join(words) + r'(?![\w-])', re.I)


def read_register(path):
    """register.txt: words the threads write and Udi has not; each fails in the form listed."""
    out = []
    if not os.path.exists(path):
        return out
    for l in open(path, encoding='utf-8').read().split('\n'):
        l = l.strip()
        if not l or l.startswith('#'):
            continue
        w, _, alt = l.partition(' --- My English: ')
        # "word (except in a term)": the word stands inside a term of a paper, as "simply undertaken" of the Calculus.
        ex = re.match(r'(.*?)\s+\(except in ([^)]*)\)$', w)
        rx, exempt = None, None
        if ex:
            w, term = ex.group(1).strip(), ex.group(2).strip()
            if norm(term).startswith(norm(w) + ' '):
                rest = [re.escape(x) for x in norm(term)[len(norm(w)):].split()]
                rx = re.compile(r'(?<![\w-])' + r'\s+'.join(re.escape(x) for x in norm(w).split(' '))
                                + r'(?![\w-])(?!\s+' + r'\s+'.join(rest) + r'(?![\w-]))', re.I)
            else:
                exempt = term
        out.append(('a word Udi has not written', w, rx or phrase_regex_literal_words(w), exempt,
                    alt or 'write the plain word Udi uses (register.txt)'))
    return out


def words_of(text):
    return re.findall(r"[\w'-]+", text.lower())


def close_matches(text, entries, threshold=0.75):
    """Each Wrong text that the text holds, or holds a passage close to: a window of the text's words whose
    word sequence matches the Wrong text's at the ratio threshold or more (difflib)."""
    out = []
    lines = text.split('\n')
    toks = []
    for no, line in enumerate(lines, 1):
        for w in words_of(strip_code(line)):
            toks.append((w, no))
    seq = [w for w, _ in toks]
    for e in entries:
        wrong = words_of(e['Wrong'])
        n = len(wrong)
        if n == 0:
            continue
        best = (0.0, None)
        for size in range(max(1, n - 2), n + 3):
            for i in range(0, max(0, len(seq) - size) + 1):
                win = seq[i:i + size]
                if not win:
                    continue
                r = difflib.SequenceMatcher(None, wrong, win, autojunk=False).ratio()
                if r > best[0]:
                    best = (r, i, size)
        if best[0] >= threshold:
            r, i, size = best
            # A passage at least as close to the entry's Right text as to its Wrong text is the Right text, or its
            # like, and passes (Coordination #17, 2026-11-22: section 41's Right text failed as close to its Wrong).
            right = words_of(e.get('Right', ''))
            if right and difflib.SequenceMatcher(None, right, seq[i:i + size], autojunk=False).ratio() >= r:
                continue
            # The text holds the Right text whole, and the passage lies in it (Code #43, 2026-11-27: the Right text
            # "any of the three may be empty" failed as 98% close to its Wrong, "any of the three empty").
            if right and any(seq[j:j + len(right)] == right and j <= i and i + size <= j + len(right) + 2
                             for j in range(max(0, i - len(right)), i + 1)):
                continue
            no = toks[i][1]
            found = ' '.join(seq[i:i + size])
            kind = 'wrong text' if r >= 0.999 else 'close to a wrong text (%d%%)' % round(100 * r)
            alt = e.get('Right', '') + ((' (' + e['Why'] + ')') if e.get('Why') else '')
            out.append((no, kind, found, alt))
    return out


def sentences(text):
    t = re.sub(r'\b(e\.g|i\.e|cf|etc|vs|Fig|Sec|Def|No)\.', lambda m: m.group(0).replace('.', '§'), text)
    t = re.sub(r'(\d)\.(\d)', r'\1§\2', t)
    parts = re.split(r'(?<=[.?!])\s+(?=[A-Z"“(0-9])', t.strip())
    return [p for p in parts if re.search(r'[A-Za-z]', p)]


def strip_code(line):
    return re.sub(r'`[^`]*`', ' ', line)


# Syntax and usage: the constructions of claudese.md, as patterns over a sentence.  Each is
# (name, regex, My English).  A sentence that matches fails.
INANIMATE = (r'(?:graph|definition|section|field|literature|tool|compiler|checker|check|filter|design|'
             r'schema|theorem|proof|lemma|table|figure|appendix|model|framework|construction|condition|'
             r'obligation|rule|clause|degree|machine|program|code|text|paper|pragma|record|log|run|'
             r'protocol|calculus|language|semantics|type|system|platform|layer)s?')
AGENTIVE = (r'(?:decides?|answers?|asks?|tells?|reveals?|captures?|wants?|knows?|sees?|supplies|supply|'
            r'makes? it precise|meets?|hands?|insists?|refuses|forgets?|remembers?|chooses|cares?|'
            r'admits?|demands?|heals?|signs? nothing|says? nothing|cannot say)')
# The nouns of a person or of a session, who may give, start or require.
PERSONS = (r"(?:persons?|people|part(?:y|ies)|agents?|members?|guardians?|wards?|threads?|sessions?|coordinator|owners?|issuers?|"
           r"holders?|parents?|child|children|authors?|readers?|writers?|participants?|friends?|Udi|Code|Coordination|Audit)")
SYNTAX = [
    # Udi, 2026-12-29 13:46 UTC, to Maths #50 (claudese.md, 44): "NEVER say  A and B when A implies B !!!".
    ('two counts of one thing, "has one X and one Y"', r'\b(?:has|have|with)\s+(?:exactly\s+|only\s+)?(one|a single)\s+[\w-]+\s+and\s+(?:exactly\s+|only\s+)?\1\s+[\w-]+',
     'if the first implies the second, say the first; else two sentences (claudese.md, 44)'),
    ('a consequence said beside its cause', r',?\s\b(?:and|but)\s+(?:so|hence|thus|therefore|consequently|accordingly|as a result|as a consequence|it follows that)\b(?!\s+(?:on|forth|far|long|much|many)\b)'
     # ", and so may Mira": Mira may too, which is no consequence.
     r'(?!\s+(?:may|can|must|will|does|do|did|is|are|has|have)\s+(?:(?-i:[A-Z])[\w-]*|the|an?|each|every|any|all|he|she|they|it|his|her|their)\b)',
     'say the one thing, and show it by an example (claudese.md, 44)'),
    ('a mathematical object, a text or a tool as the actor',
     r'\b(?:(?:the|a|an|this|that|its|each|every)\s+(?:[\w-]+\s+){0,2})?' + INANIMATE + r'\s+(?:does not\s+|cannot\s+|can\s+|will\s+|must\s+)?' + AGENTIVE + r'\b',
     'name who does what, with the plain verb (claudese.md, constructions 1 and 31)'),
    ('"not X but Y"', r'\bnot\s+(?!only\b)[^.;:!?]{1,60}?,?\s+but\s+(?!also\b)',
     'state each side plainly (claudese.md, construction 2)'),
    ('"not only X but also Y"', r'\bnot only\b[^.;:]{1,80}\bbut also\b', 'state each side plainly (claudese.md, construction 2)'),
    ('a cleft', r'(?:^|[.;:]\s+)(?:[Ww]hat|All that|Whatever)\s+[^.;:?]{2,80}?\s+(?:is|are|was)\s+(?:that\s+)?',
     'subject, verb, object: "the central bank\'s issuance bounds the coins" (claudese.md, construction 7)'),
    ('a cleft', r'\bIt is (?:the\s+)?\w+(?:\s+\w+){0,4} (?:that|who|which) (?!is\b)',
     'subject, verb, object (claudese.md, construction 7)'),
    ('"X is no Y"', r'(?<!there )(?<!There )\b(?:is|are|was|were)\s+no\s+(?!longer\b|more\b|need\b|one\b|other\b|such\b|later\b|earlier\b|less\b|different\b)\w+',
     '"is not a Y" (claudese.md, construction 15)'),
    ('a bare possessive as predicate', r"\b(?:is|are|was|were)\s+(?:each\s+|every\s+|the\s+)?(?:[\w-]+'s|his|hers|theirs|ours|yours)\s*(?:[.;,!?)]|$|alone|only)",
     '"Goodfriend draws the distinction" (claudese.md, construction 8)'),
    ('an elided verb', r',\s+(?:its|their|his|her|the)\s+[\w-]+\s+(?:the|a|an|its|their|his|her)\s+[\w-]+(?:\'s)?\s*(?:[,.;]|$)',
     'write the verb: "its value being the issuer\'s credit" (claudese.md, construction 3)'),
    ('a fronted participle', r'(?:^|[.;]\s+)(?:[A-Z][a-z]{3,}ed(?!\s+[A-Z])|Having\s+\w+)\b[^,.;:]{0,60},\s',
     'start with the subject: "a contract meeting these conditions has the property" (claudese.md, construction 6)'),
    ('a negative restatement', r'\b(?:and|but)\s+(?:by|of|to|in|for|from|with)\s+no\b(?!\s+one\s+else)',
     'state what holds, once (claudese.md, construction 21)'),
    ('a suffix listing what a quantifier covers', r'\b(?:whoever or whatever|whatever or whoever|by (?:them|him|her|it) or by)\b',
     'delete it (claudese.md, construction 19)'),
    ('an adjective of a relation before a plural', r'\b(?:have|has|had|with)\s+(?:disjoint|distinct|equal|identical|separate|overlapping|matching|different)\s+\w+s\b',
     '"the closures of the two transactions are disjoint" (claudese.md, construction 18)'),
    ('a noun elided after a number', r'\b(?:one|two|three|four|each|both|either)\s+of\s+(?:a|an|each|every|its|their)\s+(?:kind|sort|type|class)\b',
     'name the thing counted: "between two wards", "between a ward of C1 and a ward of C2"'),
    ('a noun elided after a number', r'\b(?:one|two|three|four)\s+of\s+(?:a|an|each|every)\b(?!\s+(?:\w+\s+){0,2}(?:of|in)\b)',
     'name the thing counted: "between two wards"'),
    ('"kind" for a class the text already names', r'\b(?:of|in|by|each|every|its|their|this|that|same|other|one|any)\s+kinds?\b',
     'name the class: "ward", "coin", "act"'),
    ('the same noun on both sides of a preposition', r'\b([a-z]{4,})\s+(?:for|with|as)\s+(?:a|an|the|its|their|each|every|another)?\s*\1\b',
     'say each thing once, by its name: "Community Network extends Backed Community"'),
    ('a gloss after a colon or dash naming the quantity', r'\b(?:what (?:it|they|she|he) (?:holds|can reach|knows|sees))\b',
     'name the quantity (claudese.md)'),
    ('"X-dependent" as a predicate', r'\b[\w]+-dependent\b', 'say who decides: "is a question for each jurisdiction" (claudese.md)'),
    ('a demand of a thing', r"\b(?:its|this|that|whose)\s+demands?\b|\b(?:specification|paper|section|text|contract|clause|definition|theorem|work|design|protocol|standard|law|rule|model|tool|program|system|framework|method|test)s?(?:'s|s')?\s+demands?\b|\bdemands?\s+of\s+(?:the|a|an|its|this|that|their)\s+(?:specification|paper|section|text|contract|clause|definition|theorem|work|design|protocol|standard|law|rule|model|tool|program|system|framework|method|test)",
     'requirement: "its requirement is ours"; demands come from a person (Udi, 2026-11-22, claudese.md)'),
    ('a negative restatement after "only"', r"\bonly\b[^.;:?!]{1,80},?\s+and\s+not\b|\bonly\b[^.?!]{1,100}[;,]\s+(?:and\s+|but\s+)?(?:the|its|their|no|nothing|none)\b[^.;?!]{0,40}\b(?:does|do|is|are|did|was|were|will|can|need)\s+not\b|\bonly\b[^.;?!]{1,100},\s+and\s+no\s+[a-z]+\s+[a-z]+s\b",
     'delete what "only" already excludes: "Supporting another distribution only requires changing how an activation time is drawn." (Udi, 2026-11-22; claudese.md, 36)'),
    ('a text giving no reason', r"\b(?:contract|paper|clause|section|text|definition)\s+gives\s+no\s+reason\b",
     'say who knows no reason: "we know no reason for it" (claudese.md, construction 31)'),
    ('a rule told by what is not consent', r"\bis\s+not\s+(?:his|her|their|Udi's)\s+(?:consent|approval|permission|agreement|yes)\b",
     'say what holds, in one sentence (Udi, 2026-11-22 23:21 UTC: "too wordy and in Claudese, try to say it in one short sentnece"; claudese.md, 22)'),
    ('a rule told as a story of steps', r"\b(?:at|after|upon|on)\s+(?:his|her|their|Udi's)\s+(?:yes|approval|consent)\b,?\s+(?:the|a|an|its|his|her|their)\s+\w+\s+(?:gets|receives|takes|is\s+given)\b",
     'the rule, once, in one sentence (Udi, 2026-11-22 23:21 UTC; claudese.md, 23)'),
    ('an act written as a noun', r"\bthe\s+(?:draw|drawing|making|taking|doing|giving|picking|sending|setting)\s+of\s+(?:a|an|the|its|their|each|every)\b",
     'write the verb: "how an activation time is drawn" (Udi, 2026-11-22)'),
    ('a symbol defined in words', r"\bwhere\s+\$?[A-Za-z][A-Za-z0-9_']{0,2}\$?\s+is\s+(?:its|their|the\s+(?:pair|tuple|triple|label|name|clause|number|string)s?\b)",
     'define a symbol by an equation, with its type: "where n = (k, a)" (Udi, 2026-11-22 22:05 UTC, Calculus)'),
    ('a new word, then its restatement', r"\b(?:is|are|be)\s+(?:its|their|the)\s+[a-z]+,\s+(?:the|its|their|a|an)\s+[a-z]+\s+(?:of|from|in)\b",
     'one name, defined once; no gloss (style guide, 8; Udi, 2026-11-22 22:05 UTC)'),
    ('"guarded at"', r'\bguard(?:ed|s)?\s+at\b', '"guarded by X"; an atom is required or added at a role (claudese.md)'),
    ('a proposal left out for its cost', r'\b(?:because of|for) (?:its|the) cost\b|\bwhatever (?:its|the) cost\b', '"If cost is very high, state it." (claude.md)'),
    ('"turns on"', r'\bturns?\s+on\s+(?:its|the|whether|a|an|their)\b', '"is subject to" (claudese.md)'),
    ('"provides for"', r'\bprovides? for\b', 'say what the work is (claudese.md)'),
    ('"decide to"', r'\b(?:may|can|must|will)\s+decide\s+to\b', '"Alice may redeem a Bob-coin" (the Calculus\'s revision rules)'),
    ('"by an act of"', r'\bby an act of (?:both|all|each|every)\b', 'name who acts: "Alice and Bob may jointly ..."'),
    ('connective filler', r'(?:^|[.;]\s+)(?:That said|It is worth noting|Notably|Crucially|Importantly|Interestingly|Indeed|Against this|But what if|One may conceive|Of course|In other words|Put differently|To be sure)\b', 'delete it (style guide, 20)'),
    ('a verb chosen for drama', r'\b(?:is|are|was|be) healed\b|\b(?:admits|diverges|reintroduces|demands)\b', 'the plain verb: "X requires Y" (style guide, 19)'),
    ('a proof sketch', r'\bproof\s*\(?\s*sketch\b|\bit can be shown\b|\bthe proof proceeds\b', 'a complete proof, or a citation (style guide, 15)'),
    ('a revision that mentions the earlier version', r'\b(?:in the earlier version|previously|we now|this replaces|is now|are now|no longer reads)\b', 'state what is (style guide, 24)'),
    ('a hedge', r'\b(?:may allow|can support)\b', 'state what is (style guide, 17)'),
    ('"theirs" with no one named', r'(?:^|[.;:]\s+)(?:(?!\b(?:[Pp]ersons?|[Mm]embers?|[Pp]eople|[Pp]art(?:y|ies)|[Pp]articipants?|[Ff]riends?|[Gg]uardians?|[Ww]ards?|[Oo]wners?|[Uu]sers?|[Aa]gents?|[Tt]hey|[Hh]e|[Ss]he|[Ww]ho|[A-Z][a-z]+ and [A-Z][a-z]+|Alice|Bob|Carol|Dan|Eve)\b)[^.;:])*?\btheirs\b', 'name whose: "facts of a supercontract", "an act of that supercontract" (claudese.md, 38)'),
    ('a rule said as a restriction, "may X only as Y"', r'\bmay\s+(?:\w+\s+){1,8}?only\s+(?:as|by|through|via|in)\b', 'say what holds: "An act of G that changes a fact of a supercontract is an act of that supercontract" (claudese.md, 38)'),
    ('a trailing clause that repeats what the sentence holds', r'\b([a-z]{4,}?)s?\b[^.;]*\b(?:while|as long as|so long as|whenever) (?:it|he|she|they|its \w+|the \w+) (?:has|have|holds|hold|is|are|keeps|keep) (?:an?|its|their|the|one) \1s?\b', 'delete it: "A ward takes an act by one of its guardians" says the ward has a guardian (claudese.md, 39)'),
    ('a second condition joined to the first, "where X and while Y"', r'\b(?:where|when|if|once)\b[^.;]*\band (?:while|as long as|so long as|whenever|provided)\b', 'one condition, said once (claudese.md, 39)'),
    ('"allow it the act"', r'\ballow(?:s|ed)? (?:it|him|her|them|the \w+) (?:the|an?|that|this) (?:act|acts|step|move|action)\b', 'name who may do what: "a guardian allowed the ward to take the act" (claudese.md, 39)'),
    ('an apology for what is not, "X is not defined: ..."', r'\b(?:is|are|was|were|remains?) (?:not|never)(?: \w+ly)? (?:defined|well[- ]defined|allowed|permitted|possible|supported|valid|admitted)\b', 'delete it, or say what holds: a definition defines what it defines (claudese.md, 41)'),
    # The subject may have a symbol and five words: "No agent of B is given to y only by a functional computable atom."
    # (claudese.md, 43; Code T50, 2026-12-28).
    ('a rule said as what is excluded, "No X does Y"', r"(?:^|[.;:]\s+)No (?:[\w′'-]+ ){1,5}?[a-z]+s\b", 'say what holds: "If a contract inherits from two subcontracts of a contract T\', they cite different acts of T\'." (claudese.md, 40)'),
    ('stacked relative clauses, "that are X of a Y and cite Z of it"', r'\b(?:that|which|who) (?:[a-z]+ ){1,8}?of (?:[a-z]+ ){1,4}?and (?:[a-z]+ ){1,6}?of (?:it|them|that|this)\b', 'name the thing, then say what holds of it, one clause each (claudese.md, 40)'),
    ('"read as"', r'\b(?:read|reads) as (?:one|a|an|the)\b', 'state the fact: "holdings form a graph" (claudese.md)'),
    ('"move" for a step', r'\b(?:one|two|three|a|single|each|this|that) moves?\b', 'name the construct, the component or the step (claudese.md)'),
    ('"X is its Y"', r'\b(?:is|are) (?:its|their) (?:\w+ )?(?:life|soul|heart|essence|core|story|nature|point)\b', 'state the fact (claudese.md)'),
    ('an adjective of a relation before a plural', r'\b(?:pairwise\s+)?disjoint\s+(?!from\b|union\b|sets?\b|and\b)[a-z]\w*', '"the closures of the two transactions are disjoint" (claudese.md, construction 18)'),
    ('"extends with changes"', r'\bextends? with changes\b|\breplaces\b(?= (?-i:[A-Z]))', 'the Calculus\'s relation: "Bonds extends Coins" (style guide, 36)'),
    ('"of its own" as emphasis', r'\bof\s+(?:its|their)\s+own\b(?!\s+[a-z])', '"a literature", "a separate program"; "its own coins" stands (claudese.md)'),
    ('an undertaking not written with "will"', r'\b(?:[Uu]ndertakes? to|shall)\b', '"will" (the Calculus\'s revision rules)'),
    ('emphasis', r'\b(?:at any time|at face value|the sole|whether or not)\b', 'delete it (style guide, 17)'),
    ('a forward reference', r'\b(?:defined|given|stated) below\b', 'move the definition earlier (style guide, 12)'),
    ('"grassroots social contract"', r'\bgrassroots social contracts?\b', '"grassroots contract" (style guide, 36)'),
    ('"Yes, but only if"', r'\byes,? but only if\b', '"No, not unless X" (claude.md)'),
    ('a dash-list glossing "every"', r'\bevery\s+\w+(?:\s+\w+)?\s*(?:---|—|--)\s*\w', 'the rule, once (claudese.md, construction 23)'),
    ('"X is no Y" with a predicate noun', r'\band no \w+ of (?:it|them|him|her)\b', 'state what it is (claudese.md, construction 15)'),
    ('the present tense for what may happen',
     r"\b(?:which|that|whom|where|when|if|unless|until|once)\s+(?:a|an|the|its|their|his|her|each|every|any|this|that|some|no)\s+(?:[\w'-]+\s+){0,3}?(?!(?:is|has|was|does)\b)[a-z]{2,}(?:s|es)\s+or\s+(?!(?:is|has|was|does)\b)(?:[a-z]{2,}(?:s|es)|not)\b",
     '"which a local state may pass or fail": a modality, or the past or future; the present only for what is (Udi, 2026-11-23 22:58 UTC; claudese.md, 32)'),
    # Udi, 2026-11-25 to 2026-11-27, writing-style-guide.md 41 and 12: "1. NO VERBIAGE  2. NO UNNECESSARY FORMAL
    # SYMBOLISM"; each rule below is one of his rejected texts, named in tests.tsv.
    ('a symbol defined by a formula', r"\b[A-Za-z]\w*\([A-Za-z]\)\s*(?::=|=)",
     'name the notion in words: "A variable of a type that includes an agent is an agent variable." (Udi, 2026-11-27, style guide 12)'),
    ('an equation of symbols in a sentence', r"(?<![\w$\\])[A-Z]['+-]?\s*=\s*[A-Z]\w*(?:[+-](?![\w(])|\s*<-)",
     'say it in words: "Its head has only atoms" (Udi, 2026-11-27 22:23 UTC, style guide 41)'),
    ('a set formula with words in it', r"\{[^{}]{0,30}\s:\s[^{}]*\b(?:is|are|occurs?|differs?|and)\b",
     'one sentence for what the set is (Udi, 2026-11-27 22:23 UTC, style guide 41)'),
    ('symbols for what words say', r"\b[A-Z]\w*\([A-Z]\)(?=[^.;]*\b[a-z]{3,} [a-z]{2,} [a-z]{2,}\b[^.;]*\b[A-Z]\w*\([A-Z]\))|\b(?:of|in|to|from) [A-Z][+-](?=[\s.,;:)])",
     'plain words: "An agent variable in a head atom occurs as an agent of the clause or in a primitive body atom." (Udi, 2026-11-27, style guide 41)'),
    ('a quantifier over named symbols', r"\b[Ff]or (?:every|each|all) [a-z]+ [A-Z]\w? of [A-Z]\w?\b",
     'say which ones: "A clause whose graph is not connected has a guard in each of its connected components." (Udi, 2026-11-27 22:21 UTC)'),
    ('"positive atom"', r"\bpositive atoms?\b", '"atom": "An atom is always positive, no need to say." (Udi, 2026-11-27 22:07 UTC)'),
    ('a definition by what is not', r"(?:^|[.;]\s+)An? [\w-]+(?: [\w-]+)? is an? [\w-]+ that (?:is|are) not\b",
     'say what it is: "a literal is an atom or a negated atom" (Udi, 2026-11-27 22:07 UTC)'),
    ('a definition that says nothing', r"\b[Aa]n? ([a-z]+) ([a-z]+) is an? \2 of (?:the|a|an) \1\b",
     'delete it: "huh? a rose is a rose is a rose?" (Udi, 2026-11-27 22:07 UTC)'),
    ('an account of a definition\'s history', r"\bhas no notion of\b|\bsince (?:the|this|that|it) [\w ]{0,30}?introduces\b",
     'recall the definition, with no account of its history (Udi, 2026-11-27 21:53 UTC)'),
    ('a supposition that restates a hypothesis', r"\b[Ss]uppose that\b[^.;]*,\s+while\b|\bfrom some [a-z]+ on\b",
     'name the definition: "Let a class [t] meet the hypothesis of steadiness (Definition Steady)" (Udi, 2026-11-27 14:08 UTC)'),
    ('a conclusion by analogy', r"\bas (?:(?:they|it|we|he|she) (?:do|does|did) )?for (?:the|a|an|its|their)\b",
     'state the fact and its reason, in its own sentence (Udi, 2026-11-27 14:20 and 14:21 UTC)'),
    ('an elided "may be"', r"\b(?:any|each|all|both|none|either|one) of the [a-z]+ (?:empty|equal|true|false|nonempty|non-empty|finite|infinite|distinct|zero)\b",
     '"any of the three may be empty" (Udi, 2026-11-25 23:32 UTC)'),
    ('a metaphor of being', r"\b(?:is|are|was|were|becomes?) an? (?:route|path|road|door|doorway|gate|gateway|window|bridge|channel)\b",
     'the plain verb: "may be taken under the conditions of one line alone" (Udi, 2026-11-26 16:56 UTC)'),
    ('a text as the actor of "say"', r"\b(?:pragma|schema|clause|rule|logic|contract|text|definition|section|paper)s?\s+says?\s+(?:them|it|that|so|this|what|which|who|whom|how|where|when)\b",
     'name who writes what: "We write the Logic pragmas of Guardians again" (Udi, 2026-11-26 17:50 UTC)'),
    ('"what names X" for the thing named', r"\bwhat (?:names|counts as|makes up|stands for|amounts to)\b",
     'name the thing and who names it (Udi, 2026-12-08 20:59 UTC: "each contract says what names its activity. - huh? Claudese")'),
    ('"what X has" for a thing it names', r"\bwhat (?:the|its|their|a|an) [a-z]+ (?:has|have|holds|gives)\b",
     'name the thing (Udi, 2026-11-26 17:50 UTC)'),
    ('"with what X added"', r"\bwith what (?:both|each|either|all|it|they|the two)\b|\beach with [^.;]{1,60}?\badded\b",
     '"with the conditions, the consents and the effects that either of them added to it" (Udi, 2026-11-26 20:42 to 20:48 UTC)'),
    ('a loose comparison', r"\bdiffer(?:s)? in more\b|\bdiffer only in what\b", 'state the rule once (Udi, 2026-11-26 20:48 UTC)'),
    ('an act written as a noun', r"\bthe (?:additions|removals|changes|omissions) of (?:both|each|all|either|the two|them)\b",
     'write the verb: "that either of them added to it" (Udi, 2026-11-26 20:46 UTC)'),
    ('"bring X to Y"', r"\bbring\b[^.?]{1,40}?\bto [A-Z]", 'say what the text will say: "Shall VMAT say of madGLP what IGLP says?" (Udi, 2026-11-26 22:06 UTC)'),
    ('a question listing the mechanics after a colon', r"Q:[^?\n]*\w:\s[^?\n]*\?", 'one short question (Udi, 2026-11-26 22:06 UTC)'),
    # Udi, 2026-11-28 14:53 to 15:19 UTC, to vGLP #30, style guide 12: "Something of a certain class ... is x if
    # [certain conditions hold of x]"; never "an x is so and so".
    # A relative clause defines no term: "A guardian that is a ward takes its acts by its guardians in turn"
    # (reported by Maths #50, 2026-12-28 14:58 UTC; Code T50).
    ('a definition that starts with the defined term', r"(?:^|[.;:]\s+)An? [a-z]+(?: (?!(?:that|which|who|whose)\b)[a-z]+)?(?: [a-z])?(?: of [A-Z]\w*)? is an? [a-z]+(?: [^\s.;]+){3,}",
     'name the larger class first: "A proper ground instance a of an implication of G is an act of G" (Udi, 2026-11-28 15:18 UTC, style guide 12)'),
    ('a defined kind left as a condition', r"\bis an? [^.;]{1,60}?\bif (?:it|they) (?:is|are) (?!not\b)[a-z]+\s*(?:[.;]|$)",
     'put the kind in: "A proper ground instance a of an implication of G is an act of G" (Udi, 2026-11-28 15:06 UTC)'),
    ('notation in a sentence of its own', r"\b[Ww]e write [^.;]{1,30}?\bfor (?:the|a|an|its|their)\b",
     'name it in the sentence that defines it: "with A(a) its participants, Q(a) its guards" (Udi, 2026-11-28 15:16 UTC)'),
    # Udi, 2026-11-28 16:04, 16:12 and 20:44 UTC, to Calculus #13: "note that gives is Claudese"; "can you speak English?"
    ('"gives" of an operation, a contract, a paper, a section or a clause',
     r"\b(?:operation|contract|paper|section|clause|definition|theorem|lemma|construction|rule|schema|procedure|program|appendix|chapter)s?(?:\s+\d+(?:\.\d+)*)?(?:\s+(?:of|in)\s+[^.;,]{1,40}?)?\s+gives?\b",
     '"applied to grassroots contracts produces a grassroots contract"; a section presents or explains (claudese.md; Udi, 2026-11-28 16:12 UTC)'),
    ('"requires" with a clause and no "that"',
     r"\brequires?\s+(?!that\b)(?:(?!(?:that|how|what|which|who|whom|whether|where|when|if)\b)(?![\w-]+ing\b)[\w'-]+\s+){1,4}?(?:is|are|was|were|be|has|have|holds?|knows?)\b",
     '"requires that x and y are friends" (Udi, 2026-11-28 16:04 UTC)'),
    # Udi, 2026-12-13 17:36 UTC, of the coordinator's "I recommend that their threads go on from the repos and the mail,
    # with no word from you to those sessions": "dont talk Claudese to me!".
    ('a verb that names no act', r"\b(?:go(?:es|ing)?|went|carr(?:y|ies|ied|ying)|proceed(?:s|ed|ing)?|continu(?:e|es|ed|ing)|pick(?:s|ed|ing)?\s+up|mov(?:e|es|ed|ing)\s+on)\s+(?:on\s+|ahead\s+|forward\s+)?from\b",
     'name the act: "their threads read the repos and the mail, and do the next step of their handovers"'),
    ('a negative tail on what the reader does not do', r",\s+(?:with\s+no|without(?:\s+an?|\s+any)?)\s+[\w-]+(?:\s+[\w-]+){0,3}?\s+(?:from|by|of)\s+(?:you|Udi|him|yours)\b",
     'delete it: the sentence says what is done, and what he does not do follows from it (style guide, 17 and 20)'),
    # Udi, 2026-12-13 19:25 UTC, of the coordinator's "Solution: each fact has the name of its activity, and an activity is
    # the acts of a run with one name; the rules and the proofs stay as they are.": "this is Claudese".
    ('a "with" that may attach to either of two nouns', r"\b[a-z]+s\s+of\s+(?:a|an|the|each|every|its|their)\s+[a-z]+\s+with\s+(?:one|a|an|the|its|their|no|two|three|some|each|every|the same)\s+[a-z]+",
     'say which has it, with a verb: "the acts of a run that carry the same name"'),
    ('"has" for what a thing names or carries', r"\bha(?:s|ve)\s+the\s+(?:name|number|type|key|label|identity|address|date|sign|signature)s?\s+of\b",
     'the plain verb, with its object: "each fact names its activity"'),
    # Udi, 2026-12-13 20:36 UTC, of the coordinator's "a contract that depends on Organisation may also be taken with any
    # contract that inherits from Organisation": "may also be taken - NEVER TALK CLAUDESE TO ME".
    ('a passive that names no act and no one who acts', r"\b(?:contract|subcontract|schema|clause|paper|program|platform|app|language|protocol|pragma|definition|theorem|rule)s?\b[^.;:?!]{0,70}?\b(?:may|can|could|must|will|might)\s+(?:also\s+|then\s+|now\s+)?be\s+(?:taken|used|had|put|run|made|done|combined|paired|joined|placed|set)\s+(?:together\s+)?(?:with|beside|alongside|next to)\b",
     'name who does what: "Alice, a participant of a Cooperative, books in it by Booking:1"; or the defined relation: "is a subcontract of"'),
    # Udi, 2026-12-13 20:37 UTC, of the coordinator's four lines "No contract is made until a person asks for it. / Booking
    # is written once, of Organisation. / ... / It is Booking with each predicate of Organisation renamed to that predicate
    # of Cooperative.": "are you talking to me? try my english".  The answer told as the mechanism, not as the fact.
    ('a statement by what does not happen until', r"(?:^|[.;]\s+)No\s+[\w-]+(?:\s+[\w-]+)?\s+(?:is|are|was|were|will be|may be)\s+[a-z]+(?:ed|en|de|ne|wn|lt|nt)\s+(?:until|unless|before)\b",
     'say what holds: "Booking is written once, for any organisation."'),
    ('a phrase hung on a participle by a comma', r"\b(?:written|made|built|defined|stated|taken|given|printed|compiled)\s+(?:once|again|twice|anew),\s+of\s+\w",
     'say what it is for: "Booking is written once, for any organisation"'),
    ('the mechanism in place of the fact', r"\bwith\s+(?:each|every|all|its|the|their)\s+[\w-]+(?:\s+of\s+[\w-]+)?\s+(?:renamed|replaced|changed|mapped|rewritten|swapped|turned|bound|substituted)\s+(?:to|by|with|into|for)\b",
     'say what holds for the person: "A cooperative is an organisation. So Alice, a participant of a cooperative, may book in it by Booking:1."'),
    # Udi, 2026-12-14 05:19 UTC, of the coordinator's "claudese.md stays as the list of the check.": "my english?".
    # A file as the subject of "stays as" with a noun for its role, where the fact is what the check does with it;
    # and a list named by "of" with the tool that reads it, where a list is "of" its entries.  "the logic stays as
    # it is" (Udi, 2026-11-26 17:50 UTC, style guide 41) is not this: there "as" opens a clause.
    ('a role named by "as" and a noun, where an act is meant',
     r"\b(?:stays?|stayed|staying|remains?|remained|remaining|serves?|served|serving|functions?|functioned|functioning)\s*,?\s+as\s+(?:the|a|an|its|their|our|his|her|one|another)\s+[a-z][\w-]*",
     'say who does what with it, with the plain verb: "The check will go on testing every text against claudese.md" (the coordinator\'s rewriting, 2026-12-14 05:20 UTC)'),
    ('a list named by what reads it',
     r"\blists?\s+of\s+(?:the|this|that|its|our|their)\s+(?!(?:people|children|men|women|staff|data|mail|work|rest|code|content|text|material|evidence|information|software|above|following|same|latter|former)\b)[a-z]+(?<!s)(?=\s*(?:[.,;:!?)]|$)|\s+(?:and|or|but|is|are|was|were|will|would|may|must|can|stays?|remains?|has|have|in|on|at|to|by|that|which)\b)",
     'a list is "of" its entries; say who reads it, with the verb: "the list that the check reads"'),
    # Udi, 2026-12-23 20:53 and 20:56 UTC, to Maths #43, of three sentences of a definition of the Calculus: "Claudese!";
    # "update the program to recognise the text I stated as Claudese (for a deep reason, not just the example)".
    # The three: "In each implication of the result and in its origin, it is in place of the predicate of its name that
    # G or G' declares."; "In its implications and their origins, a predicate that it declares is also in place of each
    # predicate, with the same name and origin, of a contract that it omits."; "For each implication C of a contract that
    # it omits, it has an implication with the origin of C, its predicates so replaced, or with that origin lifted."
    # The deep reason has two parts.  The reader cannot tell which thing each "it" and "its" is: the sentence names
    # other things first, or has the pronoun before its noun, and names a thing by clauses hung on clauses.  And the
    # sentence says how one symbol is put for another in a text, the mechanism, where a definition says what a thing has.
    ('"it" after a fronted phrase that names other things',
     r"(?:^|[.;:]\s+)(?:In|For|Of|With|By|At|On|Under|Among|From|Within)\s+(?!the future\b|the past\b|the end\b|the meantime\b|(?:this|that|each|either|every|any|such a|the first|the second|the last) case\b|general\b|practice\b|addition\b|particular\b|fact\b|turn\b|short\b|total\b|all\b|the same way\b)(?:each|every|a|an|the|its|their|any|all|this|that|these|those|some|two|both)\s[^.;:]{3,140}?,\s+it\s+(?:also\s+|then\s+)?(?:is|are|has|was|will|may|must|can|does|[a-z]+s)\b",
     'name the thing: the reader takes "it" for a thing of the fronted phrase (claudese.md, 42)'),
    ('a pronoun before the thing it stands for',
     r"(?:^|[.;:]\s+)(?:In|For|Of|With|By|At|On|Under|Among|From|Within)\s+(?:each of |all of |every one of |any of )?(?:its|their)\s[^.;:,]{3,80},\s+(?:a|an|each|every|the|no|some)\s",
     'name the thing first: "In the implications of the union, ..." (claudese.md, 42)'),
    ('one thing said to be "in place of" another',
     r"\b(?:is|are|was|were|be|being|stands?)\s+(?:also\s+|then\s+)?in place of\s+(?:the|each|every|a|an|its|their|that|those|any)\b",
     'say what the thing has, never how one symbol is put for another (claudese.md, 42; claude.md, My English, 8: "never the mechanism")'),
    ('the mechanism in place of the fact', r"\bso\s+(?:replaced|renamed|rewritten|substituted|changed|mapped|swapped)\b",
     'say what the thing has, never how one symbol is put for another (claudese.md, 42)'),
    ('an elided verb', r",\s+(?:its|their)\s+[\w-]+\s+(?:so\s+)?[a-z]+(?:ed|en|wn)\s*(?:[,.;]|$)",
     'write the sentence with its verb, and name the thing (claudese.md, construction 3, and 42)'),
    ('a noun cut from its "of" by a phrase between commas',
     r"\b[a-z]+,\s+(?:with|in|at|by|under)\s+[^,.;]{3,50},\s+of\s+(?:a|an|the|each|every|its)\b",
     'one clause to a noun: say the second in a sentence of its own (claudese.md, 42)'),
    ('a relative clause inside a relative clause',
     r"\bthat\s+(?:[\w′'-]+\s+){1,6}that\s+(?:[\w′'-]+\s+){1,4}[a-z]+s\s+(?:has|have|is|are|holds)\b",
     'one clause to a noun: "no two of its predicates have one name" (claudese.md, 40 and 42)'),
    # Udi, 2026-12-28 18:11 to 18:15 UTC, to Distributed #16, of five texts for one sentence (claudese.md, 43; reported
    # by Distributed #16, mail of 2026-12-28 18:16 UTC): "why? issue and proposed solution?"; "OK, try to state it
    # positivelyt"; "does this say: ... or what?"; "which the act requires. - huh?"; "finally!".  The five: "No agent of B
    # is given to y only by a functional computable atom."; the account by W7, W8 and Propose; "Each agent of an atom of B
    # that is not an agent of C occurs in a primitive atom of B_y."; "an agent that a condition of the act names, and that
    # is not a participant of the act, is named by a fact of the guard, which the act requires."; "So the guard takes each
    # such agent from a fact of its own, and never from a computable atom."  The constructions that a program can test
    # (Coordination T25, mail of 2026-12-28 18:24 UTC; Code T50): what is excluded said twice, "No ... only by"; "is given
    # to" with no person who gives; an exception inside the subject; a negative tail.  In --udi, a thing named by a letter
    # fails, and a clause after the last comma, ", which the act requires.", is a check: both are in check(), below.
    ('a rule said as what is excluded, twice: "No X ... only by Y"', r"(?:^|[.;:]\s+)No [^.;:?!]{1,120}?\bonly\b",
     'say what holds, the thing named first: "Each agent that the conditions of an act name is a participant of the act, or is named by a condition on the guard." (claudese.md, 43)'),
    ('"is given to", with no person who gives', r"\b(?:is|are|was|were|be|been|being)\s+given\s+to\b(?![^.;:?!]*\bby\s+(?:[\w'-]+\s+){0,3}?" + PERSONS + r"\b)",
     'name who does what, with the plain verb (claude.md, My English, 2; claudese.md, 43)'),
    ('an exception inside the subject, "Each X that is not a Y of Z ..."',
     r"(?:^|[.;:]\s+)(?:Each|Every|An?|The|Any|All)\s+[^.;:]{1,70}?\s(?:that|which|who)\s+(?:is|are)\s+not\s+(?:an?|the)\s+[\w-]+\s+of\b[^.;:]{1,60}?\s(?:is|are|occurs?|has|have|may|must|can|[a-z]+s)\b",
     'the two cases side by side: "is a participant of the act, or is named by a condition on the guard" (claudese.md, 43)'),
    ('a negative tail, ", and never from X"', r",\s+(?:and|but)\s+(?:never|not)\s+(?:from|by|of|to|in|for|with|at|on|as)\b",
     'delete it: say what holds, and stop (claude.md, My English, 3 and 4; claudese.md, 43)'),
    # Udi, 2026-12-30 06:35 UTC, "yes", in Papers Grassroots (claudese.md, 45 to 47; Coordination T25's mail of 06:37 UTC; Code T51).
    # 45: "if four hold".  "the two", "all three" and "these four" refer to things the text has named, and stand.
    ('a number in place of what it counts',
     r"\b(?:if|when|whenever|where|unless|until|once|iff|provided|that)\s+(?:exactly\s+|only\s+|at least\s+|at most\s+)?"
     r"(?:two|three|four|five|six|seven|eight|nine|ten|eleven|twelve)\s+(?:hold|are|were|have|must|may|can|will|do|follow|apply|suffice|remain|fail|occur|exist|differ|agree)\b"
     r"|(?:(?:^|[.;:]\s+)|\b(?:then|and|or|but)\s+)(?:exactly\s+|only\s+|at least\s+|at most\s+)?(?:two|three|four|five|six|seven|eight|nine|ten|eleven|twelve)\s+hold\b",
     '"if the following conditions hold:", and the list; or name what is counted (claudese.md, 45)'),
    # 48 (Udi, 2027-01-01 08:06 UTC, in a remark on a paper; Coordination T26's mail of 18:47 UTC): each sentence that ends with "only".
    ('a sentence that ends with "only"', r"\bonly\s*(?:[.!?;](?=\s|$|['\")\]])|$)",
     'delete "only", or write it before what it limits: "the act may be proposed only with its tuple" (claudese.md, 48)'),
    # 46: "Proposition 1 is of each run"; "the statement is by Theorem 2".  "of the same degree", "of the form" and "the proof is by induction" stand.
    ('the verb left out before "of"',
     r"\b(?:is|are|was|were)\s+(?:also\s+|only\s+|then\s+|not\s+)?of\s+(?:each|every|all|any|both|a|an|the|its|their|this|that|these|those)\s+"
     r"(?!(?:[\w-]+\s+)?(?:same|form|forms|kind|kinds|type|types|sort|sorts|class|size|length|degree|order|shape|rank|arity|opinion|view|essence|utmost|highest|greatest|value|quality|nature|age|importance|interest|use|concern)\b)[\w$\\]",
     'write the verb: "Proposition 1 holds for each run" (claudese.md, 46)'),
    ('the verb left out before "by"',
     r"(?<!proof )(?<!proofs )\b(?:is|are|was|were)\s+(?:also\s+|then\s+)?(?:immediate\s+)?by\s+(?:(?:Theorem|Lemma|Proposition|Corollary|Definition|Claim|Observation|Section|Equation|Rule|Condition|Axiom)s?[~\s]+[^\s,.;:)]+"
     r"|[A-Z]\d+|\\(?:c|C|auto|eq)?ref\{[^}]*\}|(?:the|this|that|its|a|an)\s+(?:[\w-]+\s+){0,2}?(?:theorem|lemma|proposition|corollary|definition|claim|hypothesis|assumption|axiom)s?\b[^,.;:)]{0,40}?)(?=\s*(?:[,.;:)]|$|and\b|or\b))",
     'write the verb: "the statement follows from Theorem 2" (claudese.md, 46)'),
    # 47: "A guard y of g comes to be willing i."  "come to know" and "come to interact" stand.
    ('"comes to be"', r"\b(?:come|comes|came|coming)\s+(?:[a-z]+ly\s+|then\s+|later\s+)?to\s+be\b", '"becomes": "A guard becomes willing" (claudese.md, 47)'),
    ('a vague abstraction for a fact', r'\b(?:in (?:effect|essence)|at (?:heart|its core)|the (?:heart|crux|essence) of|boils? down|in its own right)\b',
     'state the fact'),
]
CASED = ('the verb left out before "by"', 'a rule said as what is excluded', 'an exception inside the subject', 'a fronted', 'a cleft', 'the same noun', 'an undertaking', 'a mathematical object', 'a symbol defined by', 'an equation',
         'symbols for', 'a quantifier over', 'a definition that starts', 'notation in', 'a definition by', 'a definition that', 'a supposition', '"bring', 'a question listing')
SYNTAX = [(n, re.compile(r, 0 if n.startswith(CASED) else re.I), a) for n, r, a in SYNTAX]


PAPER_ONLY = ('a revision that mentions the earlier version',)


PERSON_WORD = re.compile(r"\b(?:persons?|people|part(?:y|ies)|agents?|members?|guardians?|wards?|Alice|Bob|Carol|Dave|Wendy|Will|"
                         r"s?he|her|his|him|who|whom|whose|someone|we|our|us|you|your|Udi|threads?|sessions?|coordinator|"
                         r"owners?|issuers?|holders?|parents?|child|children|authors?|readers?|writers?|participants?|friends?)\b")


def syntax(line, mode='paper'):
    out = []
    for n, rx, a in SYNTAX:
        if mode == 'udi' and n in PAPER_ONLY:
            continue
        for m in rx.finditer(line):
            out.append((n, m.group(0).strip(), a))
    return out


def approved_spans(line):
    """The spans of the line that are a Right text of section 41, word for word: Udi approved each, so a ban
    of claudese.md or register.txt inside one does not fail it ("the act may then be taken under the
    conditions of one line alone", Udi, 2026-11-26 16:56 UTC, holds "alone")."""
    out = []
    for r in RIGHTS:
        for m in r.finditer(line):
            out.append((m.start(), m.end()))
    return out


RIGHTS = []


# Sources (Udi, 2026-12-09 18:14 UTC: "NEVER WORK FROM MEMORY only from prime sources"; and 18:12 UTC,
# of three wrong claims on speech acts written to him from memory: "You can NEVER invent or hallucinate!!!!").
# In --udi and --mail: a text that says it comes from memory fails; a text that states something of a work,
# an author, a law or a paper fails unless it names the source that was read: a path with its commit, or a URL.
SOURCE_RULE = 'name the source you read, its path and its commit (Udi, 2026-12-09 18:14 UTC: "NEVER WORK FROM MEMORY only from prime sources")'
MEMORY = [re.compile(p, re.I) for p in (
    r"\bfrom\s+(?:my|our|its|their)?\s*(?:own\s+)?(?:memory|recollection)\b",
    r"\bown knowledge\b",
    r"\bas (?:I|we) (?:recall|remember)\b",
    r"\bif (?:I|we) (?:recall|remember)\b",
    r"\b(?:I|we) (?:recall|remember) that\b",
    r"\bto (?:the best of )?(?:my|our) knowledge\b",
    r"\bno source (?:was )?read\b",
    r"\bwithout (?:reading|having read) (?:it|them|the (?:book|paper|source|text)s?)\b",
)]
# A sentence that reports another's past answer from memory, "The coordinator said, from its own knowledge,
# that ...", reports the fault and does not commit it; "I answered from memory" commits it.
REPORT = re.compile(r"\b(?:said|wrote|told|answered|claimed|stated)\b")
FIRST = re.compile(r"(?<![\w'])(?:I|we|We|my|our|Our|My)(?![\w'])")
NOT_AUTHORS = set('''I He She They We It This That These Those The A An In On Of For To And But Or If When Then So Yes No Q
Request Udi Claude Code Coordination Calculus Website Audit Children Helper Mac Cloud Cowork GitHub Overleaf Alice Bob Carol Dave
Eve Orga Grupo Each Every All Some Its Their His Her Our My Your Section Definition Theorem Lemma Clause Later Prior Marriage
Exchange Befriending Monday Tuesday Wednesday Thursday Friday Saturday Sunday January February March April May June July August
September October November December Sent Read Main Phones Villagers Currencies Monotonic Legal Optimiser Merged Done Once Does
Do Did What Which Who Whom How Why Where After Before Since Because Both Here There Now Also Only Note Please Until While Whether
Nothing Anything Everything Nobody Somebody Everyone Correction Date Blocking From Message End Re Task Commit Branch Merge Today
Tomorrow Yesterday Tonight Not Yet Your Any One Two Three Four Five Six Seven Eight Nine Ten First Second Third Last Next'''.split())
NOT_AUTHORS.update('You Say With Tmp Finding Live Logic Interface Implementation Owner Decider Vocabulary Clock Trust'.split())
import glob as _glob
for _f in [os.path.join(ROOT, 'calculus', 'NAMES.txt'), os.path.join(ROOT, 'organisation', 'projects.md')] + \
        _glob.glob(os.path.join(ROOT, 'programs', '**', '*.txt'), recursive=True):
    # The names of our contracts, their acts and our projects are not authors: "App holds", "Swap writes".
    try:
        NOT_AUTHORS.update(re.findall(r"(?<![\w'])[A-Z][a-z]{2,}(?![\w'])", open(_f, encoding='utf-8').read()))
    except OSError:
        pass
CLAIM_VERBS = (r'(?:writes|wrote|says|said|argues|argued|holds|held|counts?|counted|notes|noted|requires|required|defines|defined|'
               r'proves|proved|shows|showed|claims|claimed|uses|used|calls|called|introduces|introduced|treats|treated|'
               r'discusses|discussed|observes|observed|distinguishes|classifies|classified|names|named|gives|gave|insists|'
               r'denies|denied|accepts|accepted|rejects|rejected|includes|included|lists|listed|states|stated)')
WORK_NOUNS = (r'(?:examples?|book|papers?|theory|definitions?|law|account|view|work|words|arguments?|claims?|thesis|analysis|'
              r'notions?|concepts?|classification|acts|taxonomy|model|theorem|proof|lemma|results?|sentence|lectures?|essay|'
              r'collective|cooperative|illocutionary|performative|felicity|conditions)')
NAME = r"(?<![\w'])([A-Z][a-z]{2,}(?:-[A-Z][a-z]+)?)"
CLAIMS = [
    ('an author as the actor', re.compile(NAME + r"(?:\s+(?:and|&)\s+[A-Z][a-z]{2,})?(?:\s+\w+){0,2}?\s+" + CLAIM_VERBS + r"\b")),
    ("an author's work", re.compile(NAME + r"'s(?:\s+\w+){0,2}?\s+" + WORK_NOUNS + r"\b")),
    ('an author and a year', re.compile(NAME + r"(?:'s)?(?:(?:\s+[\w-]+){0,4}\s+\((?:1[5-9]|20)\d\d[a-z]?\)|\s+(?:1[5-9]|20)\d\d[a-z]?(?![\w-]))")),
    ('a body of work', re.compile(r"\b(?:the\s+)?(?:classical|standard)\s+theory\b|\b(?:later|prior|earlier|previous|recent)\s+work\b|\bthe literature\b", re.I)),
    ('a law', re.compile(r"\b(?!Definition\b|Section\b)(?:[A-Z]\w+\s+)+(?:Act|Regulation|Directive|Statute)\b|\bArticle\s+\d+\b")),
    ('a paper', re.compile(r"\b(?:the|this|that|its|their|[A-Za-z]+'s)\s+(?:paper|book|abstract|appendix|(?:Section|Definition|Theorem|Lemma|Proposition)\s+[\w.]+)\s+(?:also\s+)?" + CLAIM_VERBS + r"\b")),
]
COMMIT = re.compile(r'(?<![\w/])(?=[0-9a-f]*\d)(?=[0-9a-f]*[a-f])[0-9a-f]{7,40}(?![\w])')
PATH = re.compile(r'[\w.-]+/[\w./-]+|\b[\w-]+\.(?:tex|pdf|md|txt|glp|py|bib|dart|sh)\b')
URL = re.compile(r'https?://\S+')


def has_source(text):
    """A path or a repo's name with a commit, a URL, or a file of /mnt/project-files."""
    text = re.sub(r'"[^"]*"|“[^”]*”', ' ', text)
    if URL.search(text) or re.search(r'/mnt/project-files/\S+', text):
        return True
    return bool(COMMIT.search(text)) and (bool(PATH.search(text)) or bool(re.search(r'\b[A-Za-z][\w-]+\s+(?:at\s+)?' + COMMIT.pattern, text)))


def quoted(line):
    """The spans of quoted text: a quotation of Udi's or of a source is not the writer's claim."""
    return [(m.start(), m.end()) for m in QUOTE.finditer(line)]


def sources(text):
    out = []
    lines = text.split('\n')
    sourced = has_source(text)
    for no, raw in enumerate(lines, 1):
        qs = quoted(raw)
        for s in sentences(raw) or [raw]:
            at = raw.find(s)
            for rx in MEMORY:
                for m in rx.finditer(s):
                    if any(a <= at + m.start() and at + m.end() <= b for a, b in qs):
                        continue
                    if REPORT.search(s) and not FIRST.search(s):
                        continue
                    out.append((no, 'from memory', m.group(0), 'read the prime source and say what it says, with its path and commit; never work from memory (Udi, 2026-12-09 18:14 UTC)'))
        if sourced:
            continue
        line = strip_code(raw)
        qs = quoted(line)
        for kind, rx in CLAIMS:
            for m in rx.finditer(line):
                if m.groups() and m.group(1) in NOT_AUTHORS:
                    continue
                if any(a <= m.start() and m.end() <= b for a, b in qs):
                    continue
                out.append((no, 'claim without its source: ' + kind, m.group(0), SOURCE_RULE))
    return out


# Each source a text names is verified (the coordinator, 2026-12-09 18:59 UTC, under Udi's word of 18:14 UTC:
# "how to ensure that rules are ALWAYS followed. I leave it up to you"): a commit id must exist in a clone of the
# repo, or on GitHub, and a path must exist in a clone, in /mnt/project-files, or at a commit the text names.
# A text whose commit or path is not found fails.
import subprocess
PROJECT_FILES = '/mnt/project-files'
VPATH = re.compile(r'(?<![\w:/.-])(?:~?/[\w.-]+(?:/[\w.@+-]+)+|[\w.-]+(?:/[\w.@+-]+)+)(?<![.,;:])')


def clones():
    """The git clones beside this one and in the usual places, this one first."""
    out, seen = [], set()
    bases = [os.path.dirname(ROOT), os.path.dirname(os.getcwd()), os.getcwd(), '/home/claude', '/home/user',
             '/Users/udi/Grassroots'] + [b for b in os.environ.get('CHECK_REPOS', '').split(':') if b]
    for d in [ROOT] + [os.path.join(b, n) for b in bases if os.path.isdir(b) for n in sorted(os.listdir(b))]:
        r = os.path.realpath(d)
        if r in seen or not os.path.exists(os.path.join(d, '.git')):
            continue
        seen.add(r)
        out.append(d)
    return out


def git_has(d, obj):
    return subprocess.run(['git', '-c', 'safe.directory=*', '-C', d, 'cat-file', '-e', obj],
                          capture_output=True).returncode == 0


def repo_names(word):
    """The GitHub repos a word before a commit may name: the word itself, and projects.md's repos of the project."""
    names = [word]
    try:
        for l in open(os.path.join(ROOT, 'organisation', 'projects.md'), encoding='utf-8'):
            cells = [c.strip() for c in l.split('|')]
            if len(cells) > 4 and cells[1].lower() == word.lower():
                names += [r.strip() for r in cells[3].split(';') if r.strip()]
    except OSError:
        pass
    return names


def github_has(repos, sha):
    for repo in repos:
        for owner in ('EShapiro2', 'udi-shapiro', 'danbachar'):
            r = subprocess.run(['gh', 'api', 'repos/%s/%s/commits/%s' % (owner, repo, sha), '--silent'],
                               capture_output=True)
            if r.returncode == 0:
                return True
    return False


def verify(text):
    out = []
    if mode_skip_verify():
        return out
    cs = clones()
    found = {}
    named = [m.group(1) for m in re.finditer(r'\b(?:EShapiro2|udi-shapiro|danbachar)/([\w.-]+)', text, re.I)]
    for no, raw in enumerate(text.split('\n'), 1):
        # A commit in double quotes is mentioned, not named as a source read: "3f0e2b1", a wrong id reported.
        raw = re.sub(r'"[^"]*"|“[^”]*”', lambda q: ' ' * len(q.group(0)), raw)
        for m in COMMIT.finditer(raw):
            sha = m.group(0)
            if sha in found:
                continue
            # The repo is named in up to 8 words before the commit or after it, or as owner/repo anywhere in the text.
            words = re.findall(r'[A-Za-z][\w-]+', raw[max(0, m.start() - 80):m.start()])[-8:][::-1] + \
                re.findall(r'[A-Za-z][\w-]+', raw[m.end():m.end() + 80])[:8] + named
            repos = []
            for w in words:
                repos += [r for r in repo_names(w) if r not in repos]
            hit = [d for d in cs if git_has(d, sha + '^{commit}')]
            if not hit:
                # A clone of the repo named may be behind: fetch it and look again.
                for d in cs:
                    b = os.path.basename(d).lower()
                    if any(b == r.lower() or b.startswith(r.lower() + '-') for r in repos):
                        subprocess.run(['git', '-c', 'safe.directory=*', '-C', d, 'fetch', '-q', '--all'], capture_output=True)
                        if git_has(d, sha + '^{commit}'):
                            hit.append(d)
            found[sha] = hit
            if not hit and not github_has(repos, sha):
                out.append((no, 'source not found', sha, 'the commit is in no clone and not on GitHub; name a commit you read from its git log'))
    commits = [(d, s) for s, ds in found.items() for d in ds]
    fenced = False
    for no, raw in enumerate(text.split('\n'), 1):
        # A line of a fenced code block is a command for Udi, whose paths are
        # where it runs, on the server or the Mac, not sources read (repos.md,
        # "Git and shell": "real absolute paths"; Website T9, 2026-12-18).
        if raw.strip().startswith('```'):
            fenced = not fenced
            continue
        if fenced:
            continue
        if URL.search(raw):
            raw = URL.sub(' ', raw)
        # A path in double quotes is mentioned, not named as a source read: a file to be written, "docs/x.md".
        raw = re.sub(r'"[^"]*"|“[^”]*”', lambda q: ' ' * len(q.group(0)), raw)
        for m in VPATH.finditer(raw):
            p = re.sub(r':\d+(?:-\d+)?$', '', m.group(0))
            if not (re.search(r'\.\w{1,5}$', p) or p.startswith(('/', '~')) or p.count('/') >= 2) or re.search(r'[<>*{}]', p):
                continue
            if not re.search(r'[A-Za-z]', p) or re.match(r'^\d+(?:/\d+)+$', p):
                continue
            if not re.search(r'\.\w{1,5}$', p) and not p.startswith(('/', '~')) and not known_dir(p.split('/')[0], cs):
                continue  # "what/which/who/how" is prose, not a path
            if path_exists(p, cs, commits):
                continue
            out.append((no, 'source not found', p, 'the path is in no clone, not in /mnt/project-files and not at a commit named; name the path you read'))
    return out


def known_dir(first, cs):
    return os.path.isdir(os.path.join(PROJECT_FILES, first)) or any(os.path.isdir(os.path.join(d, first)) for d in cs) \
        or any(os.path.basename(d).lower() == first.lower() for d in cs)


_PF = []


def project_files():
    """The files of /mnt/project-files, by their paths below it, for a path named relative to one of its folders."""
    if not _PF:
        _PF.append(set())
        n = 0
        for top, dirs, files in os.walk(PROJECT_FILES):
            dirs[:] = [x for x in dirs if not x.startswith('.') and x != 'uploads']
            for f in files:
                _PF[0].add(os.path.relpath(os.path.join(top, f), PROJECT_FILES))
                n += 1
            if n > 50000:
                break
    return _PF[0]


# The files of /mnt/project-files that a right text of tests.tsv names, which --test takes as there: each project has
# project files of its own, and the test is of the rules, the same in every project and on every machine.
TEST_FILES = set()


def path_exists(p, cs, commits):
    q = os.path.expanduser(p)
    if q in TEST_FILES:
        return True
    if q.startswith('/'):
        return os.path.exists(q) or os.path.exists(q.rstrip('/'))
    parts = q.split('/')
    tails = [q] + (['/'.join(parts[1:])] if len(parts) > 1 else [])
    for t in tails:
        if os.path.exists(os.path.join(PROJECT_FILES, t)):
            return True
        for d in cs:
            if os.path.exists(os.path.join(d, t)):
                return True
        for d, s in commits:
            if git_has(d, '%s:%s' % (s, t.rstrip('/'))):
                return True
    # A path named relative to a folder the text names, "feedback/Legal.md" of a folder of /mnt/project-files.
    if any(f == q or f.endswith('/' + q) for f in project_files()):
        return True
    # A file since deleted, "tables/q1.md, deleted": in the history of this clone or of a clone with a commit named.
    for d in [ROOT] + sorted({d for d, s in commits}):
        for t in tails:
            r = subprocess.run(['git', '-c', 'safe.directory=*', '-C', d, 'log', '--all', '-1', '--format=%h', '--', t, ':(glob)**/' + t],
                               capture_output=True, text=True)
            if r.stdout.strip():
                return True
    return False


def mode_skip_verify():
    return os.environ.get('CHECK_NO_VERIFY') == '1'


# A marked item: deleted text is ~~text~~, the tildes touching the text; inserted text has U+0332 after every character
# (claude.md, Papers).
INSERTED = '\u0332'
DELETED = re.compile(r'(?<![\w~])~~(?=[^\s~])(?:(?!~~).)*?(?<=[^\s~])~~(?![\w~])')


# A clause of a contract in a text for Udi: its number, if it has one, and its legal modality (GGGA T6, 2026-12-29 14:11 UTC).
CLAUSE = re.compile(r'^\s*(?:\d+[.)]\s+)?[■◆○]\s')


def is_marked(line):
    return INSERTED in line or DELETED.search(line) is not None


def revised(line):
    """A marked line as it will stand after the revision: the deleted text dropped, the inserted text plain."""
    return re.sub(r'[ \t]{2,}', ' ', DELETED.sub('', line).replace(INSERTED, ''))


def revised_text(text):
    """The text with each marked line as it will stand; the lines keep their numbers."""
    return '\n'.join(revised(l) if is_marked(l) else l for l in text.split('\n'))


def unfenced(text):
    """The text with each line of a fenced code block, and its fences, left empty: a command for Udi is
    one line of shell, its steps joined by ';' and its paths absolute (repos.md, "Git and shell"), not prose."""
    out, fenced = [], False
    for l in text.split('\n'):
        if l.strip().startswith('```'):
            fenced = not fenced
            out.append('')
        else:
            out.append('' if fenced else l)
    return '\n'.join(out)


# In a message to Udi, a thing named by a letter, "No agent of B is given to y", "a primitive atom of B_y", where the
# message has no noun before the letter, as "a contract G" (claudese.md, 43, fault 2: "name things by letters, B, C, y
# and B_y, where each has a plain name"; Udi, 2026-12-26 15:52 UTC, style guide 41: a thing named again and again in a
# sentence has a variable, "A name w in T").  A marked item is the paper's text and is not tested so.
LETTER = re.compile(r"\b(?:of|to|in|from|by|for|with|on|at)\s+([B-HJ-PR-Z]|[b-hj-oq-z])(?![\w'’′-])(?!\.\w)")
SUBSCRIPT = re.compile(r"(?<![\w/.-])[A-Za-z]_[A-Za-z0-9]+\b(?![/.]\w)")
NOT_A_NOUN = set('of to in from by for with on at into onto over under and or but than that then when where not is are was has let'.split())
LETTER_ALT = 'name the thing: "the conditions of the act", "the guard"; or give the letter with its noun first, as "a contract G" (claudese.md, 43)'


def introduced(letter, text):
    for m in re.finditer(r"([A-Za-z][\w'-]*)\s+" + re.escape(letter) + r"(?![\w'’′-])", text):
        w = m.group(1)
        if w == 'Let' or (len(w) >= 3 and w.lower() not in NOT_A_NOUN):
            return True
    return False


# Style guide, 12 (Udi, 2026-12-30 06:35 UTC, "yes"): "A definition of more than 140 words is broken into several, unless it lists
# the transactions of one transition system", "a formula counted as one word".  A definition is a LaTeX environment whose name
# begins with "definition" or is "defn", or, in a plain text, a paragraph that begins "Definition 3".
DEFINITION = re.compile(r"\\begin\{(definition\w*|defn)\*?\}(.*?)\\end\{\1\*?\}", re.S)
PLAIN_DEFINITION = re.compile(r"^[ \t>*_#]*Definition\s+[\d.]+.*?(?=\n\s*\n|\Z)", re.S | re.M)
FORMULA = re.compile(r"\$\$.*?\$\$|\\\[.*?\\\]|\\\(.*?\\\)|(?<!\\)\$.*?(?<!\\)\$|\\begin\{(equation|align|gather|multline|array)\*?\}.*?\\end\{\1\*?\}", re.S)
DEFINITION_WORDS = 140


def definition_words(body):
    """The words of a definition, a formula counted as one word, with no comment, label or command."""
    t = re.sub(r'(?<!\\)%.*', ' ', body)
    t = FORMULA.sub(' F ', t)
    t = re.sub(r'\\(?:label|vspace|hspace)\*?\{[^}]*\}|\\(?:begin|end)\{[^}]*\}(?:\[[^\]]*\])?', ' ', t)
    t = re.sub(r'\\(?:\w*ref|\w*cite\w*)\*?(?:\[[^\]]*\])*\{[^}]*\}', ' F ', t)
    t = re.sub(r'\\[A-Za-z]+\*?', ' ', t)
    return len(re.findall(r"[A-Za-z0-9][\w'’-]*", t))


def long_definitions(text):
    out = []
    for rx, k in ((DEFINITION, 2), (PLAIN_DEFINITION, 0)):
        for m in rx.finditer(text):
            n = definition_words(m.group(k))
            if n <= DEFINITION_WORDS or re.search(r'\btransactions?\b', m.group(k)) and re.search(r'\btransition system', m.group(k)):
                continue
            out.append((text.count('\n', 0, m.start()) + 1, 'long definition', '%d words' % n,
                        'break it into several; at most %d words, a formula counted as one (style guide, 12)' % DEFINITION_WORDS))
    return out


def check(text, mode, fails, checks):
    out_fail, out_check = [], []
    if mode in ('udi', 'mail'):
        out_fail += sources(text)
        out_fail += verify(text)
    if mode == 'mail':
        return out_fail, out_check
    if mode == 'paper':
        out_fail += long_definitions(revised_text(text))
    lines = unfenced(text).split('\n')
    qcount = 0
    msg_mode = mode
    unmarked = '\n'.join(strip_code(l) for l in lines if not (is_marked(l) or CLAUSE.match(l)))
    for no, raw in enumerate(lines, 1):
        # A marked item is the paper's or the contract's text: it is tested as it will stand, and in --udi as a clause.  So is a
        # line that begins as a clause does, with a legal modality.
        item = is_marked(raw) or CLAUSE.match(raw) is not None
        if is_marked(raw):
            for m in re.finditer(r'</?\s*(?:ins|del|u|s|strike|b|i|em|strong|span|mark)\b[^>]*>', raw, re.I):
                out_fail.append((no, 'HTML tag in the chat', m.group(0),
                                 'deleted: ~~text~~; inserted: U+0332 after every character; no tag (claude.md, Papers)'))
            raw = revised(raw)
        mode = 'clause' if item and msg_mode == 'udi' else msg_mode
        line = strip_code(raw)
        low = line.lower()
        spans = approved_spans(line)
        for kind, name, rx, exempt, alt in fails:
            for m in rx.finditer(line):
                if exempt and exempt.lower() in low:
                    continue
                if any(a <= m.start() and m.end() <= b for a, b in spans):
                    continue
                out_fail.append((no, kind, m.group(0), alt))
        for kind, name, rx, exempt, alt, cond in checks:
            for m in rx.finditer(line):
                out_check.append((no, kind, m.group(0), cond + ('; ' + alt if alt else '')))
        for n, found, a in syntax(line, mode):
            out_fail.append((no, 'usage: ' + n, found, a))
        for h in HEDGES:
            if h == 'possibly' and mode == 'clause':     # "Carol possibly Alice or Bob": the approved line of the persons of a contract (GFF T11, 2026-12-29)
                continue
            for m in phrase_regex(h).finditer(line):
                out_fail.append((no, 'hedge or apology', m.group(0), 'state what is (style guide, 8 and 17)'))
        for w, alt in WORDS.items():
            for m in phrase_regex(w).finditer(line):
                if not alt.lower().startswith(m.group(0).lower() + ' '):
                    out_fail.append((no, 'banned word', m.group(0), alt))
        if mode in ('paper', 'clause'):
            for w in FIRST_PERSON:
                for m in re.finditer(r'(?<![\w-])' + w + r'(?![\w-])', line, re.I if w != 'i' else 0):
                    if w == 'i' and m.group(0) != 'I':
                        continue
                    out_fail.append((no, 'first person singular', m.group(0), 'we (style guide, 1 and 5)'))
        limit = 25 if mode == 'udi' else 40
        for s in sentences(line):
            n = len(s.split())
            # Udi, 2026-12-23 20:53 UTC, to Maths #43 (claudese.md, 42): a sentence of things with three pronouns or more.
            # Approved sentences have as many, so it is a check: the writer reads it and names each thing.
            if not PERSON_WORD.search(s):
                k = len(re.findall(r"\b(?:it|its|itself|they|their|them|theirs)\b", s, re.I))
                if k >= 3:
                    out_check.append((no, 'pronouns', '%d of "it", "its", "their" in: %s ...' % (k, ' '.join(s.split()[:8])),
                                      'can the reader tell which thing each is?  Name the thing (claudese.md, 42)'))
            if n > limit:
                out_fail.append((no, 'long sentence', '%d words: %s ...' % (n, ' '.join(s.split()[:8])),
                                 'split it; at most %d words (style guide, 2)' % limit))
        if mode == 'udi':
            body = re.sub(r'^\s*(\d+[.)]|[-*])\s+', '', line)
            ss = [s for s in sentences(body) if not s.strip().startswith('Q:')]
            if len(ss) > 1:
                out_fail.append((no, 'dense line', '%d sentences on one line' % len(ss),
                                 'one fact a line (Talking to Udi)'))
            # Udi, 2026-12-13 19:25 UTC: three facts joined into one sentence by "and" and a semicolon.  One fact a line.
            unq = re.sub(r'"[^"]*"|“[^”]*”', ' ', line)
            for s1 in sentences(unq):
                if ';' in s1 and re.search(r';\s+[a-z]', s1):
                    out_fail.append((no, 'facts joined by a semicolon', s1.strip()[:60] + ' ...',
                                     'one fact a sentence, one sentence a line (claude.md, "Answering Udi")'))
                elif len(re.findall(r',\s+and\s+(?:a|an|the|it|its|they|their|each|every|he|she|we|I|this|that|[A-Z]\w+)\s+(?:[\w\'-]+\s+){0,3}?(?:is|are|was|were|has|have|will|may|must|can|stays?|does|do|did)\b', s1)) >= 2:
                    out_fail.append((no, 'facts joined by "and"', s1.strip()[:60] + ' ...',
                                     'one fact a sentence, one sentence a line (claude.md, "Answering Udi")'))
            # claude.md, My English, 4: "Delete ... the trailing clause"; claudese.md, 43: ", which the act requires."; "which
            # the act requires. - huh?".  A check and not a failure: approved texts end sentences so, as "Each project
            # has a thread, which the coordinator starts." (sessions.md).
            for s1 in sentences(line):
                t = re.search(r",\s+which\b[^,.;:?!]*[.;]?\s*$", s1)
                if t:
                    out_check.append((no, 'a trailing clause', t.group(0).strip(),
                                      'can the reader tell which thing "which" is?  Delete the clause, or say it in a sentence that names the thing (claudese.md, 43)'))
            for m in LETTER.finditer(line):
                if not introduced(m.group(1), unmarked):
                    out_fail.append((no, 'a letter for a thing that has a plain name', m.group(0), LETTER_ALT))
            for m in SUBSCRIPT.finditer(line):
                out_fail.append((no, 'a letter for a thing that has a plain name', m.group(0), LETTER_ALT))
            if '—' in line or re.search(r'\s--\s', line) or '–' in line:
                out_fail.append((no, 'dash', '—', 'write the sentence with its verb, or two sentences'))
            # Udi, 2026-11-28 15:09 UTC: "how come a session is showing this to me?" of <ins> in the chat.
            for m in re.finditer(r'</?\s*(?:ins|del|u|s|strike|b|i|em|strong|span|mark)\b[^>]*>', raw, re.I):
                out_fail.append((no, 'HTML tag in the chat', m.group(0),
                                 'deleted: ~~text~~; inserted: U+0332 after every character; no tag (claude.md, Papers)'))
            if re.search(r'(->|→|=>)', line):
                out_fail.append((no, 'arrow chain', re.search(r'(->|→|=>)', line).group(0), 'write the steps as sentences'))
            qcount += len(re.findall(r'(?<![\w])Q:', line))
            if '?' in line and 'Q:' not in line:
                out_check.append((no, 'question', line.strip()[:80], 'a question for Udi is one line, ending "Q: Do you approve?"'))
    mode = msg_mode
    if mode == 'udi':
        total = [s for l in lines if not (is_marked(l) or CLAUSE.match(l)) for s in sentences(re.sub(r'^\s*(\d+[.)]|[-*])\s+', '', strip_code(l)))
                 if not s.strip().startswith(('Q:', 'Request:'))]
        if len(total) > 4:
            out_fail.append((0, 'too many sentences', '%d sentences' % len(total),
                             'at most 3-4 terse sentences (claude.md, "Answering Udi")'))
    if mode == 'udi' and qcount > 1:
        out_fail.append((0, 'questions', '%d questions' % qcount, 'one question at a time (project instructions)'))
    return out_fail, out_check


def run_tests():
    """tests.tsv: lines "wrong<TAB>text<TAB>source" must fail and "right<TAB>text<TAB>source" must pass,
    under --paper.  Each text Udi calls Claudese is entered here as wrong, with its right text.
    A right text whose commit is in no clone of this machine, nor found on GitHub, is not tested: a collaborator has no clone of a
    private repo (Yuval, pull request 269, 2026-12-28)."""
    fails, checks = read_claudese(CLAUDESE)
    fails += read_insistence(GUIDE)
    fails += read_register(REGISTER)
    fails += read_guide_bans(GUIDE)
    wrongs = read_guide(GUIDE)
    load_rights(wrongs)
    bad = n = 0
    cs = clones()
    for l in open(TESTS, encoding='utf-8').read().split('\n'):
        if not l.strip() or l.startswith('#'):
            continue
        want, text, src = (l.split('\t') + ['', ''])[:3]
        want, _, tmode = want.partition(':')
        tmode = tmode or 'paper'
        text = text.replace('\\n', '\n')
        TEST_FILES.clear()
        if want == 'right':
            TEST_FILES.update(re.findall(r'/mnt/project-files/[\w./-]*\w', text))
        of, _ = check(text, tmode, fails, checks)
        # A wrong text that is itself a Wrong text of section 41 must fail by a rule or by another entry,
        # never by its own entry alone, or the test tests nothing (Code #43, 2026-11-27).
        others = [e for e in wrongs if norm(e['Wrong']) != norm(text)]
        of = list(of) + close_matches(revised_text(text), others if want == 'wrong' else wrongs)
        if want == 'right' and of and tmode in ('udi', 'mail') and not all(
                any(git_has(d, m.group(0)) for d in cs) for m in COMMIT.finditer(text)):
            print('not tested here, its commit is in no clone and is not found on GitHub: %s' % text)
            continue
        n += 1
        if (want == 'wrong') != bool(of):
            bad += 1
            print('%s text %s: %s (%s)' % (want, 'passed' if not of else 'failed', text, src))
    print('%d tests, %d wrong' % (n, bad), file=sys.stderr)
    rej = os.path.join(HERE, 'rejected-coordination.md')
    if os.path.exists(rej):
        blocks = read_guide(rej)
        missed = []
        for b in blocks:
            of, _ = check(b['Wrong'], 'paper', fails, checks)
            if not (list(of) + close_matches(b['Wrong'], wrongs)):
                missed.append(b['Wrong'])
        for m in missed:
            print('not yet caught: %s' % m)
        print('rejected-coordination.md: %d of %d caught' % (len(blocks) - len(missed), len(blocks)), file=sys.stderr)
    return 1 if bad else 0


def main(argv):
    mode = 'paper'
    files = []
    for a in argv[1:]:
        if a in ('--udi', '--paper', '--clause', '--mail'):
            mode = a[2:]
        elif a == '--test':
            return run_tests()
        elif a in ('-h', '--help'):
            print(__doc__)
            return 0
        else:
            files.append(a)
    fails, checks = read_claudese(CLAUDESE)
    fails += read_insistence(GUIDE)
    fails += read_register(REGISTER)
    fails += read_guide_bans(GUIDE)
    wrongs = read_guide(GUIDE)
    load_rights(wrongs)
    texts = [(f, open(f, encoding='utf-8').read()) for f in files] or [('-', sys.stdin.read())]
    failed = 0
    for name, text in texts:
        of, oc = check(text, mode, fails, checks)
        of = list(of) + close_matches(revised_text(text), wrongs)
        pre = '' if name == '-' else name + ':'
        for no, kind, found, alt in sorted(set(of)):
            print('%sline %d: %s: "%s"%s' % (pre, no, kind, found, (' --- My English: ' + alt) if alt else ''))
        for no, kind, found, note in sorted(set(oc)):
            print('%scheck: line %d: %s: "%s" --- %s' % (pre, no, kind, found, note))
        failed += len(set(of))
    print('%d failure%s' % (failed, '' if failed == 1 else 's'), file=sys.stderr)
    return 1 if failed else 0


if __name__ == '__main__':
    sys.exit(main(sys.argv))
