#!/usr/bin/env python3
"""tests.py --- the regression cases of the reviews: each tests/CASE/gr is a small set of contracts, and
tests/CASE/expect.txt what tools/gcsas.py prints for it and the schemas it writes; a case with two publication
directories, tests/CASE/old and tests/CASE/new, is one of tools/changes.py, and expect.txt is what it prints; a case
with a file tests/CASE/syntax prints the faults that tools/syntax.py finds in each contract, as well; a case with a
file tests/CASE/interface prints tools/cascade.py's contract text of each contract, as well; a case with a file
tests/CASE/relations is one of tools/relations.py, on schemas written by hand in tests/CASE/schemas, or on a
publication directory tests/CASE/pub, or, with neither, on the schemas gcsas.py prints from tests/CASE/gr.  A case with a
file tests/CASE/adopt-sphere.txt is one of tools/adopt.py on an owner's file at a text of a sphere.

    python3 tools/tests.py            run every case and compare
    python3 tools/tests.py --write    write expect.txt of every case from this run (read it before you commit it)
"""
import io, os, re, shutil, subprocess, sys, tempfile, contextlib
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import names as NM      # the names of the contracts and their files (tools/names.py, NAMES.txt)
ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(ROOT, 'tools'))
import gcsas


def reload_tools():
    """The tools again, after $CALCULUS_NAMES is set or unset: a module reads the names when it is loaded."""
    import importlib
    for m in ('names', 'gcsas', 'toglp', 'relations', 'cascade', 'ifadopt', 'changes'):
        if m in sys.modules:
            importlib.reload(sys.modules[m])


WRITTEN = ('sas', 'sasx', 'sasx-all', 'origins', 'flat', 'gx', 'back')     # what a case's run writes beside its sources


def run(case):
    """The output of a case, and nothing left beside its sources: what the run wrote is removed when it ends, so that a
    run of the tests leaves the tree as it found it."""
    try:
        return run_named(case)
    finally:
        for x in WRITTEN:
            shutil.rmtree(os.path.join(ROOT, 'tests', case, x), ignore_errors=True)


def run_named(case):
    """The output of a case; with the case's own NAMES.txt, its made-up contracts after the table's (NAMES.txt: 'A test
    may add made-up contracts ... in a table of its own'), for this process and the tools it runs."""
    extra = os.path.join(ROOT, 'tests', case, 'NAMES.txt')
    if not os.path.exists(extra):
        return run_case(case)
    os.environ['CALCULUS_NAMES'] = extra
    reload_tools()
    try:
        return run_case(case)
    finally:
        del os.environ['CALCULUS_NAMES']
        reload_tools()


def run_case(case):
    d = os.path.join(ROOT, 'tests', case)
    rel_tree = os.path.exists(os.path.join(d, 'relations')) and not os.path.isdir(os.path.join(d, 'schemas')) and not os.path.isdir(os.path.join(d, 'pub'))
    if os.path.exists(os.path.join(d, 'relations')) and not rel_tree:      # a case of tools/relations.py: schemas written by hand in schemas/, no gcsas.py
        import relations
        pub = os.path.join(d, 'pub')        # a publication directory, NAME/ for each contract
        return ['%s: %s' % (line, 'holds' if not f else 'FAILS: ' + '; '.join(f))
                for _, line, _, _, f in (relations.run(root=pub) if os.path.isdir(pub) else relations.run(root=d, schemas_dir='schemas'))]
    if os.path.isdir(os.path.join(d, 'old')) and os.path.isdir(os.path.join(d, 'new')):      # a case of tools/changes.py: two publications
        import changes
        cwd = os.getcwd()
        os.chdir(d)
        try:
            return changes.changes('old', 'new').rstrip('\n').split('\n')
        finally:
            os.chdir(cwd)
    ad = os.path.join(d, 'adopt-sphere.txt')
    if os.path.exists(ad):              # a case of adopt.py: 'LINE: NAME' a line, an owner's file of NAME with the line "% Sphere: LINE.", its text that of the digital sphere if LINE is so and of the abstract one if not
        import adopt
        out = []
        for l in [l.strip() for l in open(ad, encoding='utf-8') if l.strip()]:
            line, n = l.split(': ')
            sph = 'digital' if line == 'digital' else 'abstract'
            with tempfile.TemporaryDirectory() as t:
                os.makedirs(os.path.join(t, 'programs', 'case'))
                c, g = adopt.sphere_text(n, sph, adopt.sphere_paths(sph)[n])
                open(os.path.join(t, 'programs', 'case', NM.file_of(n) + '.txt'), 'w', encoding='utf-8').write(adopt.compose(['% Owner: a case.', '% Sphere: ' + line + '.'], c, g, None))
                for a in ([n, '--out', t], ['--adopted-check']):
                    r = subprocess.run([sys.executable, os.path.join(ROOT, 'tools', 'adopt.py')] + a, capture_output=True, text=True, env=dict(os.environ, GLP_DIR=t))
                    out += ['--- adopt.py %s, %s: exit %d' % (l, a[0], r.returncode)] + [x for x in (r.stdout + r.stderr).split('\n') if x.strip()]
                p = os.path.join(t, 'cascade', NM.file_of(n), 'relations.txt')
                out += open(p, encoding='utf-8').read().rstrip('\n').split('\n') if os.path.exists(p) else ['nothing printed']
        return out
    gcsas.ROOT = d
    f = os.path.join(d, 'notes')       # the contracts of notes of the case, whose acts an officer takes for an organisation (gcsas.NOTES)
    gcsas.NOTES = ('Notes',) + tuple(open(f).read().split() if os.path.exists(f) else ())
    for x in WRITTEN:     # what an earlier run wrote
        shutil.rmtree(os.path.join(d, x), ignore_errors=True)
    if os.path.isdir(os.path.join(d, 'stale')):      # the case is of files that an earlier run left, NAME/ of stale/ for NAME/ beside the sources
        shutil.copytree(os.path.join(d, 'stale'), d, dirs_exist_ok=True)
    gcsas.NOUNS.clear()
    gcsas.REMOVE = os.path.exists(os.path.join(d, 'remove'))      # the removal of redundant acts, for the cases that ask it
    gcsas.REMOVED.clear()
    gcsas.NO_WARD.clear()
    gcsas.binds_sas.__defaults__[0].clear()
    psi = gcsas.psi
    if os.path.exists(os.path.join(d, 'no-return')):      # a map of the tool is broken, so its result is NO with no error
        gcsas.psi = lambda entries, lex: []
    buf = io.StringIO()
    with contextlib.redirect_stdout(buf):
        sys.argv = ['gcsas.py']
        try:
            gcsas.main()
        except Exception as ex:
            print('EXCEPTION %s: %s' % (type(ex).__name__, ex))
        finally:
            gcsas.psi = psi
    out = buf.getvalue().rstrip('\n').split('\n')
    sx = os.path.join(d, 'sasx')
    for f in sorted(os.listdir(sx)) if os.path.isdir(sx) else []:
        out += ['--- sasx/' + f] + [l.rstrip('\n') for l in open(os.path.join(sx, f), encoding='utf-8')]
    if os.path.exists(os.path.join(d, 'printed')):      # the full text that gcsas.py prints
        for f in sorted(os.listdir(os.path.join(d, 'flat'))):
            out += ['--- flat/' + f] + [l.rstrip('\n') for l in open(os.path.join(d, 'flat', f), encoding='utf-8')]
    if os.path.exists(os.path.join(d, 'terms')) or os.path.exists(os.path.join(d, 'term')):      # a case of toglp.py: the term of each contract (F07, F09)
        import toglp
        root, toglp.ROOT = toglp.ROOT, d
        try:
            for f in sorted(os.listdir(sx)) if os.path.isdir(sx) else []:
                try:
                    out += ['--- term ' + f[:-4]] + toglp.contract_term(NM.name_of(f[:-4]))[0].split('\n')
                    out += ['origin %s: %s' % (s, ', '.join(cs)) for s, cs in toglp.origins(NM.name_of(f[:-4])) if re.search(r"_\d+'?$", s)]      # the acts of one name
                except Exception as ex:
                    out += ['--- term ' + f[:-4], 'EXCEPTION %s: %s' % (type(ex).__name__, ex)]
        finally:
            toglp.ROOT = root
    if os.path.exists(os.path.join(d, 'syntax')):      # a case of syntax.py: the faults of each contract by the Definition (Syntax)
        import syntax, toglp
        cwd, root, toglp.ROOT = os.getcwd(), toglp.ROOT, d
        os.chdir(d)
        try:
            w = gcsas.World(NM.names_in('gr'))
            syntax.ORIGINS.clear()
            for f in sorted(os.listdir(sx)) if os.path.isdir(sx) else []:
                fs = syntax.check(NM.name_of(f[:-4]), w)
                out += ['--- syntax ' + f[:-4]] + (fs or ['no fault'])
                if os.path.exists(os.path.join(d, 'goal')):      # what syntax/3 of programs/gsc reads, with functional and defined (toglp.py)
                    out.append('goal: %s' % toglp.syntax_goal(NM.name_of(f[:-4])))
        finally:
            os.chdir(cwd)
            toglp.ROOT = root
    rev = os.path.join(d, 'rev')
    if os.path.isdir(rev):              # a case with the texts too: tools/expand.py's expanded texts, and its --check
        ex = os.path.join(d, 'exp')
        shutil.rmtree(ex, ignore_errors=True)
        tex = tempfile.mkdtemp(prefix='tests-')
        try:
            cmd = [sys.executable, os.path.join(ROOT, 'tools', 'expand.py'), '--rev', rev, '--exp', ex, '--out', os.path.join(tex, 'x.tex')]
            r = subprocess.run(cmd, capture_output=True, text=True)
            c = subprocess.run(cmd + ['--check'], capture_output=True, text=True)
        finally:
            shutil.rmtree(tex, ignore_errors=True)
        out += ['--- expand.py: exit %d; --check: exit %d' % (r.returncode, c.returncode)]
        out += ['FAIL: ' + l[len('FAIL: '):] for l in (r.stderr + c.stderr).split('\n') if l.startswith('FAIL: ')]
        for f in sorted(os.listdir(ex)) if os.path.isdir(ex) else []:
            out += ['--- exp/' + f] + [l.rstrip('\n') for l in open(os.path.join(ex, f), encoding='utf-8')]
    if os.path.exists(os.path.join(d, 'interface')):      # a case of cascade.py's contract text: the sentence of each act is its clause's
        import cascade, toglp
        saved = cascade.ROOT, toglp.ROOT
        cascade.ROOT = toglp.ROOT = d
        gxd = os.path.join(d, 'gx')
        for f in sorted(os.listdir(gxd)) if os.path.isdir(gxd) else []:      # and gcsas.py's expanded sentences, full-pragmas.txt
            out += ['--- gx/' + f] + [l.rstrip('\n') for l in open(os.path.join(gxd, f), encoding='utf-8')]
        try:
            for f in sorted(os.listdir(sx)) if os.path.isdir(sx) else []:
                try:
                    txt = cascade.contract_txt(NM.name_of(f[:-4]))
                    out += ['--- interface ' + f[:-4]] + txt.rstrip('\n').split('\n')
                    if os.path.isdir(os.path.join(d, 'rev')):      # and, where the case has its texts, ifadopt.py's proposal to the owner
                        import ifadopt
                        sv, ifadopt.ROOT = ifadopt.ROOT, d
                        try:
                            out += ['--- interface-adopted ' + f[:-4]] + (ifadopt.adopted(NM.name_of(f[:-4]), txt) or 'none\n').rstrip('\n').split('\n')
                        finally:
                            ifadopt.ROOT = sv
                except Exception as ex:
                    out += ['--- interface ' + f[:-4], 'EXCEPTION %s: %s' % (type(ex).__name__, ex)]
        finally:
            cascade.ROOT, toglp.ROOT = saved
    if rel_tree:                        # a case of tools/relations.py on the schemas gcsas.py printed above
        import relations
        out += ['--- relations.py'] + ['%s: %s' % (line, 'holds' if not f else 'FAILS: ' + '; '.join(f)) for _, line, _, _, f in relations.run(root=d)]
    ad = os.path.join(d, 'adopt.txt')
    if os.path.exists(ad):              # a case of adopt.py: the compile of the contract it names, on the case's texts
        for n in [l.strip() for l in open(ad, encoding='utf-8') if l.strip()]:      # a contract a line, its name of one or two words
            r = subprocess.run([sys.executable, os.path.join(ROOT, 'tools', 'adopt.py'), '--tree', d, n], capture_output=True, text=True)
            out += ['--- adopt.py --tree %s: exit %d' % (n, r.returncode)] + [l for l in (r.stdout + r.stderr).split('\n') if l.strip()]
    return out


def main():
    bad, write = 0, '--write' in sys.argv
    for case in sorted(os.listdir(os.path.join(ROOT, 'tests'))):
        got, exp = run(case), os.path.join(ROOT, 'tests', case, 'expect.txt')
        if write:
            open(exp, 'w', encoding='utf-8').write('\n'.join(got) + '\n')
        ok = os.path.exists(exp) and open(exp, encoding='utf-8').read().rstrip('\n').split('\n') == got
        bad += not ok
        print('%-10s %s' % (case, 'same' if ok else 'DIFFERS'))
    print('%d cases, %d that differ' % (len(os.listdir(os.path.join(ROOT, 'tests'))), bad))
    return 1 if bad else 0


if __name__ == '__main__':
    args = sys.argv[1:]
    sys.exit(main())
