#!/usr/bin/env python3
"""ownsphere.py REPO [CLONE ...] [--check] --- the tools run on the contracts that a paper has in its own repository.

REPO/contracts/NAME/ has the contract.txt of each contract, and its logic-pragmas.txt where it has Logic pragmas.  Its
MASTER.txt names in its first line the sphere they are over, calculus/abstract or calculus/digital of this clone of GLP,
and in each further line a contract X of another repository, which CLONE is a clone of: Digital X is printed from it, as
spheres.py prints each Digital X.  To the tree of the sphere (spheres.py --tree) it adds the contracts, and runs there:

    gcsas.py       commute, return and recover, for each contract and those it inherits from
    relations.py   the relation of each first line
    syntax.py      each contract is syntactically grassroots
    expand.py      the full contracts

Where the first line of MASTER.txt has "X is written for Digital X", over calculus/digital, REPO writes X for Digital X:
the tree has Digital X for each X of REPO, printed as spheres.py prints it, so that a contract of REPO may inherit from a
contract of the digital sphere only, as Rendezvous; and what is written into REPO has X again (Maths #54, 2026-12-31).

It writes for each contract its schemas.txt, full-schemas.txt and full-contract.txt, and the commits into MASTER.txt.
With --check it writes nothing, and prints each file that differs.  It exits 1 on any fault.
"""
import os, re, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ABSTRACT = [open(os.path.join(ROOT, 'abstract', d, 'contract.txt'), encoding='utf-8').read().split('\n')[0] for d in sorted(os.listdir(os.path.join(ROOT, 'abstract')))]
PRINTED = {'schemas.txt': 'sas', 'full-schemas.txt': 'sasx', 'full-contract.txt': 'exp'}


def read(*path):
    p = os.path.join(*path)
    return open(p, encoding='utf-8').read() if os.path.exists(p) else None


WRITTEN = 'X is written for Digital X'


def digital(x, paper, src, own=()):
    """The files of Digital X, from those of X in SRC; under 'whole', its contract in full.  OWN are the contracts of
    SRC's repository that have a Digital one too."""
    import spheres as S
    for n in [x] + list(own):
        S.name(n)
    dname = {n: 'Digital ' + n for n in [x] + list(own) + [S.NM.name_of(d) for d in os.listdir(S.ABS)]}
    dname.update({n: n for d in os.listdir(S.DIG) for n in [S.NM.name_of(d)] if own and not n.startswith('Digital ')})      # of the digital sphere only
    for n in dname.values():
        S.name(n)
    text = {f: read(src, f) for f in S.FILES + (S.IFP,)}
    par = S.parents(text['contract.txt'])
    first = '\n'.join(text['contract.txt'].split('\n')[:2]) + '\n'
    out = {f: S.digital_text(x, f, text[f] or first, par, dname) for f in S.FILES}
    out['whole'] = out['contract.txt']
    first = out['whole'].split('\n')[1].replace(' inherits %s,' % x, ' inherits %s (%s),' % (x, paper), 1)
    out['contract.txt'] = '%s\n%s\n' % (dname[x], first)
    if text[S.IFP]:
        out[S.IFP] = 'Digital ' + text[S.IFP]
    if own:      # the first line of the Logic pragmas in the form of a contract's: inherits from, or is a subcontract of
        g = out['logic-pragmas.txt'].split('\n')
        g[1] = re.sub(r' inherits %s, (and )?' % re.escape(x), ' ', g[1])
        out['logic-pragmas.txt'] = '\n'.join(g)
    return out


def run(root, tool, *args):
    """A tool of ROOT/tools run in ROOT, and what it prints printed; whether it found a fault."""
    p = subprocess.run([sys.executable, os.path.join('tools', tool)] + list(args), cwd=root, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
    print(p.stdout.rstrip() + '\n', end='')
    return bool(p.returncode)


def main(argv):
    check, args = '--check' in argv, [a for a in argv if a != '--check']
    if not args:
        sys.exit(__doc__)
    src = os.path.join(args[0], 'contracts')
    master = read(src, 'MASTER.txt').splitlines()
    commits = [subprocess.run(['git', '-C', d, 'rev-parse', 'HEAD'], capture_output=True, text=True, check=True).stdout.strip() for d in [ROOT] + args[1:]]
    if len(commits) != len(master):
        sys.exit('ownsphere.py: MASTER.txt has %d lines; a clone for each line after the first' % len(master))
    out = {'MASTER.txt': ''.join(re.sub(r'(?<= at )[0-9a-f]{40}', c, l) + '\n' for l, c in zip(master, commits))}
    whole = {}
    for line, clone in zip(master[1:], args[1:]):
        d, paper = re.search(r' (contracts/\S+) \((.*)\) at ', line).groups()
        fs = digital(read(clone, d, 'contract.txt').split('\n')[0], paper, os.path.join(clone, d))
        d = 'Digital-' + os.path.basename(d)
        whole[d] = fs.pop('whole')
        out.update({os.path.join(d, f): t for f, t in fs.items()})
    mine = sorted(d for d in os.listdir(src) if read(src, d, 'contract.txt')) if WRITTEN in master[0] else []
    names_ = [read(src, d, 'contract.txt').split('\n')[0] for d in mine]
    texts = {}
    for n, d in zip(names_, mine):
        fs = digital(n, 'this repository', os.path.join(src, d), names_)
        whole['Digital-' + d] = fs.pop('whole')
        texts.update({os.path.join('Digital-' + d, f): t for f, t in fs.items()})
    plain = lambda t: re.sub(r'\bDigital (?=(?:%s)\b)' % '|'.join(sorted(map(re.escape, names_ + ABSTRACT), key=len, reverse=True)), '', t)
    get = lambda d, f: out.get(os.path.join(d, f)) or texts.get(os.path.join(d, f)) or read(src, d, f)
    dirs = sorted(({d for d in os.listdir(src) if read(src, d, 'contract.txt')} - set(mine)) | set(whole))
    titles = [get(d, 'contract.txt').split('\n')[0] for d in dirs]
    with tempfile.TemporaryDirectory() as work:
        tree = os.path.join(work, re.search(r'calculus/(\w+)', master[0]).group(1))
        if run(ROOT, 'spheres.py', '--tree', work):
            return 1
        faults = 0
        with open(os.path.join(tree, 'NAMES.txt'), 'a', encoding='utf-8') as names:
            for d, t in zip(dirs, titles):
                atom = re.sub(r'\W', '_', t.lower())
                names.write(' | '.join((t, t, d, atom, atom)) + '\n')
                rev = whole.get(d) or get(d, 'contract.txt')
                first = '\n'.join(rev.split('\n')[:2]) + '\n'
                gr = get(d, 'logic-pragmas.txt') or first
                if d not in whole and not gr.startswith(first):
                    print('contracts/%s: its Logic pragmas have another first line than its contract' % d)
                    faults += 1
                for sub, s in (('gr', gr), ('rev', rev)):
                    with open(os.path.join(tree, sub, d + '.txt'), 'w', encoding='utf-8') as f:
                        f.write(s)
        faults += run(tree, 'gcsas.py', *titles)
        jobs = [('relations.py', *titles), ('syntax.py', *titles), ('expand.py', '--rev', 'rev', '--exp', 'exp', '--out', 'expanded.tex')]
        with ThreadPoolExecutor() as pool:      # each reads what gcsas.py wrote
            faults += sum(pool.map(lambda j: run(tree, *j), jobs))
        if not faults:
            for d in dirs:
                m = d[len('Digital-'):] if d[len('Digital-'):] in mine else None
                out.update({os.path.join(m or d, f): plain(t) if m else t for f, sub in PRINTED.items() for t in [read(tree, sub, d + '.txt')]})
    for f, text in sorted(out.items()):
        if read(src, f) != text:
            if check:
                print('contracts/%s differs' % f)
                faults += 1
            elif not faults:
                os.makedirs(os.path.dirname(os.path.join(src, f)), exist_ok=True)
                with open(os.path.join(src, f), 'w', encoding='utf-8') as o:
                    o.write(text)
    print('%d contracts, %d faults' % (len(dirs), faults))
    return 1 if faults else 0


if __name__ == '__main__':
    sys.exit(main(sys.argv[1:]))
