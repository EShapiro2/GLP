#!/usr/bin/env python3
"""publish.py DIR [HELD ...] [--since OLD] --- writes into DIR what is published: one directory for each contract, with every artefact of
Figure 1 of the paper, and the programs that print them.

    DIR/NAME/contract.txt           the contract, as approved (rev/)
    DIR/NAME/logic-pragmas.txt      its Logic pragmas (gr/)
    DIR/NAME/schemas.txt            its speech-act schemas (sas/)
    DIR/NAME/full-contract.txt      the full contract: the operations of its first line and citations applied (exp/)
    DIR/NAME/full-pragmas.txt       the expanded sentences of its Logic pragmas (gx/)
    DIR/NAME/flat.txt               its flat text (flat/)
    DIR/NAME/full-schemas.txt       its expanded schemas (sasx/)
    DIR/NAME/term.glp.txt           the expanded schemas as the term GLP's checker reads (glp/)
    DIR/NAME/relations.txt          a verdict for each relation of its first line, on the schemas (tools/relations.py)
    DIR/NAME/verdict.txt, vmat.tex, interface.txt, platform.vglp, platform.glp    the abstraction cascade (cascade/NAME/)
    DIR/NAME/interface-adopted.txt  the Interface pragmas of interface.txt keyed by the titles of the contract's own
                                    clauses, for its owner's adopted file, proposed to the owner (tools/ifadopt.py)
    DIR/CHANGES.txt                 with --since OLD, a publication directory: what DIR asks of an owner who
                                    adopted OLD (tools/changes.py)
    DIR/README.md, OWNERS.md, MIGRATION.md, STATE.txt (a line for each contract: name, owner, certified, compiled (yes, no or parametric), adopted), STATUS.txt, VERDICTS.txt, tools/, tests/
"""
import os, re, shutil, sys, tempfile
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import names as NM      # the names of the contracts and their files (tools/names.py, NAMES.txt)
ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(ROOT, 'tools'))
import relations
MAP = [('rev', '%s.txt', 'contract.txt'), ('gr', '%s.txt', 'logic-pragmas.txt'), ('sas', '%s.txt', 'schemas.txt'),
       ('exp', '%s.txt', 'full-contract.txt'), ('gx', '%s.txt', 'full-pragmas.txt'), ('flat', '%s.txt', 'flat.txt'),
       ('sasx', '%s.txt', 'full-schemas.txt'), ('glp', '%s.glp.txt', 'term.glp.txt')]

COUNT = re.compile(r'(?<=[(,])\*(?=\w+\))')      # the tools' mark of the number of a counted predicate


def state(out, names):
    """STATE.txt, a line for each contract: NAME owner certified compiled adopted, each of the last three yes or no.
    The owner is read from OWNERS.md; adopted is yes when OWNERS.md says the owner's text is the same."""
    import re
    own, same, cert, comp = {}, {}, {}, {}
    for l in open(os.path.join(ROOT, 'OWNERS.md'), encoding='utf-8'):
        m = re.match(r'\| ([^|]+?) \| ([^|]+) \|[^|]*\| ([^|]*) \|', l)      # a name may be two words
        if m and m.group(1) != 'Contract': own[m.group(1)] = m.group(2).strip().replace(' ', '_'); same[m.group(1)] = m.group(3).strip() == 'same'
    for l in open(os.path.join(ROOT, 'glp', 'VERDICTS.txt'), encoding='utf-8'):
        if l.strip(): cert[NM.name_of(l.split()[0])] = l.split(None, 1)[1].startswith('syntactically_grassroots')
    for l in open(os.path.join(ROOT, 'cascade', 'STATUS.txt'), encoding='utf-8'):
        if l.strip(): comp[NM.name_of(l.split()[0])] = 'parametric' if 'a parametric contract' in l else 'platform.glp' in l
    own['Secure Friendship'] = 'SPM'      # it has no text in GLP yet; SPM's paper has it
    own['Constitution'] = 'GO'      # it has no text in GLP yet; GO's, in programs/go (Udi, 2026-11-16, to GO #7)
    own['Notes'] = 'GSC'      # new, Udi's text of 2026-11-16; no text in GLP yet (Calculus #7)
    own['Shares'] = 'GO'      # likewise
    own['Agora'] = 'Currencies'      # Udi, 2026-11-15; its owner line in GLP names Talmon, for Currencies to correct
    # The owners since the renames of 2026-11-24 (owners-2026-11-24.txt, from the list of paper owners) win over
    # OWNERS.md, which predates them; Code adopts all 91 into programs/ and cascade/ (Code #37, 2026-11-24).
    po = os.path.join(ROOT, 'owners-2026-11-24.txt')
    if os.path.exists(po):
        for l in open(po, encoding='utf-8'):
            if '\t' in l: k, v = l.rstrip('\n').split('\t'); own[k] = v; same[k] = True
    yn = lambda b: b if isinstance(b, str) else 'yes' if b else 'no'      # compiled: yes, no, or parametric, certified with no platform until instantiated
    with open(os.path.join(out, 'STATE.txt'), 'w', encoding='utf-8') as f:
        for n in names:
            f.write('%s %s %s %s %s\n' % (NM.file_of(n), own.get(n, 'none'), yn(cert.get(n)), yn(comp.get(n)), yn(same.get(n))))


def villagers():
    """The Villagers' own contracts, by their file names (VILLAGERS.txt): they stay in the Villagers repository and the
    Calculus's own copies, and are never published to GLP, whose site is the main globe (Udi, 2026-11-26 16:48 UTC:
    "the intention was that villagers-specific contracts stay there and not imported back to the main globe")."""
    p = os.path.join(ROOT, 'VILLAGERS.txt')
    return {l.strip() for l in open(p, encoding='utf-8') if l.strip()} if os.path.exists(p) else set()


def main(out, hold=()):
    """Built in a fresh directory beside OUT and moved into OUT only when nothing is missing; else OUT is left as it
    was and the exit is 1.  The Villagers' contracts are held out (villagers()), and a directory of one of them left in
    OUT by an earlier publication is removed."""
    final = os.path.abspath(out)
    out = tempfile.mkdtemp(prefix='.publish-', dir=os.path.dirname(final) or '.')
    try:
        missing, names = build(out, hold)
        if missing:
            print('%d contracts; missing: %s; nothing published in %s' % (len(names), '; '.join(missing), final), file=sys.stderr)
            return 1
        os.makedirs(final, exist_ok=True)
        for e in sorted(os.listdir(out)):          # each entry replaces the one of the same name, whole
            dst = os.path.join(final, e)
            if os.path.isdir(dst) and not os.path.islink(dst):
                shutil.rmtree(dst)
            elif os.path.exists(dst):
                os.remove(dst)
            shutil.move(os.path.join(out, e), dst)
        for f in villagers():
            if os.path.isdir(os.path.join(final, f)): shutil.rmtree(os.path.join(final, f))
        print('%d contracts in %s; missing: nothing' % (len(names), final))
        return 0
    finally:
        shutil.rmtree(out, ignore_errors=True)


def build(out, hold=()):
    names = NM.names_in(os.path.join(ROOT, 'rev'))
    vill = villagers()
    names = [n for n in names if n not in hold and NM.file_of(n) not in vill]      # a contract with no certificate is held out, and the Villagers' own
    missing = []
    for n in names:
        d = os.path.join(out, NM.file_of(n)); os.makedirs(d, exist_ok=True)
        for src, pat, dst in MAP:
            p = os.path.join(ROOT, src, pat % NM.file_of(n))
            if os.path.exists(p) and src in ('sas', 'sasx'):      # an atom of a counted predicate as the Calculus writes it, note(x,y,coin,n): the tools mark its number, *n
                t = open(p, encoding='utf-8').read()
                open(os.path.join(d, dst), 'w', encoding='utf-8').write('\n'.join(COUNT.sub('', l) if ' <-' in l else l for l in t.split('\n')))
            elif os.path.exists(p): shutil.copyfile(p, os.path.join(d, dst))
            else: missing.append('%s: %s' % (n, dst))
        open(os.path.join(d, 'relations.txt'), 'w', encoding='utf-8').write(relations.text(n, ROOT))      # tools/relations.py
        c = os.path.join(ROOT, 'cascade', NM.file_of(n))
        for f in sorted(os.listdir(c)) if os.path.isdir(c) else []:
            shutil.copyfile(os.path.join(c, f), os.path.join(d, 'interface.txt' if f == NM.file_of(n) + '.txt' else f))
        st = [l for l in open(os.path.join(ROOT, 'cascade', 'STATUS.txt'), encoding='utf-8') if l.split()[:1] == [NM.file_of(n)]]
        param = any('a parametric contract' in l for l in st)
        unc = any('platform not compiled' in l for l in st)      # its owner's pragmas fault, reported in STATUS.txt and to the owner
        unc = unc or any(l.split()[1:3] == ['not', 'certified'] for l in st)      # no certificate: published with its verdict, which the website shows, and no platform
        for f in ('verdict.txt',) if param or unc else ('verdict.txt', 'platform.glp'):      # a parametric contract has no platform until instantiated
            if not os.path.exists(os.path.join(d, f)): missing.append('%s: %s' % (n, f))
    for f, g in (('README-PUBLIC.md', 'README.md'), ('NAMES.txt', 'NAMES.txt'), ('OWNERS.md', 'OWNERS.md'), ('LAYERS.txt', 'LAYERS.txt'), ('MIGRATION.md', 'MIGRATION.md'), ('cascade/STATUS.txt', 'STATUS.txt'), ('glp/VERDICTS.txt', 'VERDICTS.txt')):
        if os.path.exists(os.path.join(ROOT, f)):
            ls = open(os.path.join(ROOT, f), encoding='utf-8').read().split('\n')
            if g in ('STATUS.txt', 'VERDICTS.txt'): ls = [l for l in ls if l.split()[:1] == [] or l.split()[0] not in vill]
            open(os.path.join(out, g), 'w', encoding='utf-8').write('\n'.join(ls))
    state(out, names)
    for d in ('tools', 'tests'):
        shutil.copytree(os.path.join(ROOT, d), os.path.join(out, d), dirs_exist_ok=True, ignore=shutil.ignore_patterns('__pycache__'))
    return missing, names


if __name__ == '__main__':
    since = sys.argv[sys.argv.index('--since') + 1] if '--since' in sys.argv else None
    args = [a for i, a in enumerate(sys.argv[1:], 1) if a != '--since' and sys.argv[i - 1] != '--since']
    r = main(args[0], args[1:])
    if r == 0 and since:       # CHANGES.txt: what this publication asks of an owner who adopted the one in SINCE
        sys.path.insert(0, os.path.join(ROOT, 'tools'))
        import changes
        open(os.path.join(args[0], 'CHANGES.txt'), 'w', encoding='utf-8').write(changes.changes(since, args[0]))
        print('CHANGES.txt written in %s, since %s' % (args[0], since))
    sys.exit(r)
