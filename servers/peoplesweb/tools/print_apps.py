#!/usr/bin/env python3
"""print_apps.py [NAME ...] --- prints the live apps of the digital sphere, each by IVMAT's compiler (programs/vglp/cva/platform), into programs/vglp/cva/web_worlds/live_sphere-<name>/, which bin/server.dart runs.

For each contract NAME of calculus/digital, or those that are named: its term, by term.sh from the tree of the spheres that calculus/tools/spheres.py --tree writes, and its program with the app and tools/site.glp.txt, by compile.sh.  Beside the program:
    KEY         the hash of the term and of what compiles it; a program with this key is not printed again
    texts.json  each directory of calculus/ whose files the program is printed from, with the hash of these files, by which tools/build.py offers the app only of the text that the page shows
The verdict of the Calculus's check on each contract of the two spheres, by its tools/syntax.py, is in web_worlds/verdicts.json, with the hash of the texts of the sphere.
A contract with no program has in its directory only KEY and refused.txt, the compiler's reason.
GLP_ROOT is the clone, the one of this file by default, and JOBS how many are printed at once, one less than the processors by default.  Two runs at once wait for each other.  The first run takes hours of one processor, and a later one prints only what changed."""
import concurrent.futures as F, fcntl, hashlib, json, os, re, shutil, subprocess, sys, tempfile

GLP = os.environ.get('GLP_ROOT') or os.path.dirname(os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))))
HERE = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
CVA, CALC = os.path.join(GLP, 'programs', 'vglp', 'cva'), os.path.join(GLP, 'calculus')
WORLDS, SITE = os.path.join(CVA, 'web_worlds'), os.path.join(HERE, 'tools', 'site.glp.txt')
CACHE = os.environ.get('APPS_CACHE') or os.path.join(HERE, 'cache', 'apps')


def hash_files(ps):
    h = hashlib.sha256()
    for p in sorted(ps):
        with open(p, 'rb') as f:
            h.update(os.path.basename(p).encode() + b'\0' + f.read() + b'\0')
    return h.hexdigest()


def files(*ds):
    return [os.path.join(r, f) for d in ds for r, sub, fs in os.walk(d) for f in fs if '/tmp.' not in r and '__pycache__' not in r]


def dir_hash(d):
    """The hash of the texts of a contract, the files of its directory."""
    return hash_files([os.path.join(d, f) for f in os.listdir(d) if f.endswith('.txt')])


def ident(name):
    return re.sub(r'[^a-z0-9]+', '_', name.lower().replace("'", ''))


def sphere_hash(s):
    d = os.path.join(CALC, s)
    return hash_files(os.path.join(d, n, f) for n in os.listdir(d) if os.path.isdir(os.path.join(d, n)) for f in os.listdir(os.path.join(d, n)))


def expand(t):
    """Writes the implications of each contract of the tree t, and returns the verdict on each."""
    os.makedirs(os.path.join(t, 'sections'), exist_ok=True)
    for tool in ('expand.py', 'gcsas.py'):
        subprocess.run([sys.executable, '-I', os.path.join('tools', tool)], cwd=t, check=True, stdout=subprocess.DEVNULL)
    out = subprocess.run([sys.executable, '-I', os.path.join('tools', 'syntax.py')], cwd=t, capture_output=True, text=True).stdout
    v = dict(re.findall(r'^(\S+) +((?:not )?syntactically grassroots)$', out, re.M))
    for n, why in re.findall(r'^(\S+) +not syntactically grassroots\n    (.*)$', out, re.M):
        v[n] = why
    return v


def tree():
    """The tree of the digital sphere with the implications of each contract, printed again where the texts or the Calculus's tools changed."""
    key, d = hash_files(files(CALC)), os.path.join(CACHE, 'tree')
    if os.path.exists(os.path.join(d, 'KEY')) and open(os.path.join(d, 'KEY')).read() == key:
        return os.path.join(d, 'digital')
    shutil.rmtree(d, ignore_errors=True)
    subprocess.run([sys.executable, os.path.join(CALC, 'tools', 'spheres.py'), '--tree', d], cwd=GLP, check=True, stdout=subprocess.DEVNULL)
    spheres = ('abstract', 'digital')
    with F.ThreadPoolExecutor(2) as ex:
        said = list(ex.map(lambda s: expand(os.path.join(d, s)), spheres))
    with open(os.path.join(WORLDS, 'verdicts.new'), 'w') as f:
        json.dump({s: {'texts': sphere_hash(s), 'verdicts': v} for s, v in zip(spheres, said)}, f, indent=1)
    os.replace(os.path.join(WORLDS, 'verdicts.new'), os.path.join(WORLDS, 'verdicts.json'))
    with open(os.path.join(d, 'KEY'), 'w') as f:
        f.write(key)
    print('the verdicts: printed')
    return os.path.join(d, 'digital')


def one(name, folder, t, tools, folders):
    out = os.path.join(WORLDS, 'live_sphere-' + folder.lower())
    env = dict(os.environ, GLPC=os.environ.get('GLPC', 'bin/glpc'))
    r = subprocess.run(['sh', os.path.join(CVA, 'platform', 'term.sh'), t, os.path.join(CALC, 'digital'), name], cwd=GLP, env=env, capture_output=True, text=True)
    if r.returncode:
        return f'{name}: no term: ' + (r.stderr.strip().splitlines() or ['?'])[-1]
    key = hashlib.sha256((tools + r.stdout).encode()).hexdigest()
    if os.path.exists(os.path.join(out, 'KEY')) and open(os.path.join(out, 'KEY')).read() == key:
        return None
    # The contracts of the term, each of the digital sphere, and with a Digital X the abstract X that has its text.
    of = [folders[c] for c in dict.fromkeys(re.findall(r"of\('([a-z0-9_]+)',", r.stdout.split('\n')[4])) if c in folders]
    ds = [d for x in of for d in ('digital/' + x, 'abstract/' + x.removeprefix('Digital-')) if os.path.isdir(os.path.join(CALC, d))]
    texts = {d: dir_hash(os.path.join(CALC, d)) for d in ds}
    with tempfile.TemporaryDirectory(dir=CACHE) as w:
        term, new = os.path.join(w, 'term'), os.path.join(w, 'app')
        with open(term, 'w', encoding='utf-8') as f:
            f.write(r.stdout)
        c = subprocess.run(['sh', os.path.join(CVA, 'platform', 'compile.sh'), term, new, SITE], cwd=GLP, env=dict(env, APP='1'), capture_output=True, text=True, errors='replace')
        if c.returncode:
            shutil.rmtree(new, ignore_errors=True)
            os.makedirs(new)
            said = [l for l in c.stderr.splitlines() if l.startswith('%% ')] or c.stderr.strip().splitlines()[-1:] or ['?']
            with open(os.path.join(new, 'refused.txt'), 'w', encoding='utf-8') as f:
                f.write('\n'.join(l.removeprefix('%% ') for l in said) + '\n')
        with open(os.path.join(new, 'texts.json'), 'w') as f:
            json.dump(texts, f, indent=1)
        with open(os.path.join(new, 'KEY'), 'w') as f:
            f.write(key)
        # The clone may have been pulled while this ran: then the next run prints it.
        if texts != {d: dir_hash(os.path.join(CALC, d)) for d in ds if os.path.isdir(os.path.join(CALC, d))}:
            return f'{name}: its texts changed meanwhile'
        old = out + '.old'
        shutil.rmtree(old, ignore_errors=True)
        if os.path.exists(out):
            os.rename(out, old)
        shutil.move(new, out)
        shutil.rmtree(old, ignore_errors=True)
    return f"{name}: {'refused: ' + said[0] if c.returncode else 'printed'}"


def main():
    digital = os.path.join(CALC, 'digital')
    if not os.path.isdir(digital) or not os.path.exists(os.path.join(CVA, 'platform', 'compile.sh')):
        print('print_apps: this clone has no digital sphere, or not its compiler')
        return
    os.makedirs(CACHE, exist_ok=True)
    os.makedirs(WORLDS, exist_ok=True)
    with open(os.path.join(CACHE, 'lock'), 'w') as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        with open(os.path.join(CALC, 'SPHERES.txt'), encoding='utf-8') as f:
            names = re.findall(r'^([^|\n]+?) \| digital \|', f.read(), re.M)
        folder = {n: n.replace("'", '').replace(' ', '-') for n in names}
        names = [n for n in names if os.path.isdir(os.path.join(digital, folder[n]))]
        folders = {ident(n): folder[n] for n in names}
        if len(sys.argv) < 2:
            for d in os.listdir(WORLDS):
                if d.startswith('live_sphere-') and d[12:] not in {folder[n].lower() for n in names}:
                    shutil.rmtree(os.path.join(WORLDS, d))
        t = tree()
        tools = hash_files(files(os.path.join(CVA, 'platform'), os.path.join(CVA, 'algorithms'), os.path.join(CVA, 'compiler')) + [SITE])
        # The first builds bin/glpc, and the others find it built.
        todo = [n for n in names if len(sys.argv) < 2 or n in sys.argv[1:]]
        with F.ThreadPoolExecutor(int(os.environ.get('JOBS') or max(1, (os.cpu_count() or 2) - 1))) as ex:
            first = [one(todo[0], folder[todo[0]], t, tools, folders)] if todo else []
            for r in first + list(ex.map(lambda n: one(n, folder[n], t, tools, folders), todo[1:])):
                if r:
                    print(r, flush=True)


if __name__ == '__main__':
    main()
