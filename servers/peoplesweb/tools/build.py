"""Build GAS, the Grassroots App Store, at peoplesweb.org, from this repository: build/www and the live worlds.

Usage (from servers/peoplesweb):  python3 -I tools/build.py

Reads the repository only: every contract with a compiled platform,
cascade/<NAME>/platform.vglp as cascade.sh records it, gets

  programs/vglp/cva/web_worlds/live_<name>/  its live harness, four persons in one
                              heap (gen_harness.py), in the scope of the canonical
                              platforms, as vGLP's plays are
  build/www/specs/<name>.json the menu the app page draws, read off the platform (menu_spec.py)
  build/www/stack/<NAME>/     the cascade's layers, which the site loads on demand

and build/www/data.js holds every contract's text, owner, the contracts it
extends, its schemas and verdict, from cascade/<NAME>/ and the NAME.txt files
under programs/, with each contract's owner and paper (tools/papers.py), and
the families' names and colours.  The pages are web/*.html, copied as they
are.  A contract's icon and family are the line its interface pragmas open
with, 'Look: <icon>, <family>' (GSC's Section 2), and web/about.json's until
its owner writes that line; web/about.json holds the site's own line for each
contract; and programs/apps/look.json each family's name and colours, which
the app's asset sync reads too.  build/ and
programs/vglp/cva/web_worlds/ are generated, gitignored, and this script rebuilds them whole.

The test site, peoplesweb.org/next (deploy/test.sh), is this script of another
branch run over the repository as main has it: GLP_ROOT names the repository,
BUILD_DIR where the site is written, and SITE_TEST=1 says that the build
writes no world, the test pages using the live server's worlds, and that the
pages are served one level below the site's root, where the API is.
"""
import ast, hashlib, json, os, re, shutil, subprocess, sys

HERE = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))   # servers/peoplesweb
GLP = os.environ.get('GLP_ROOT') or os.path.dirname(os.path.dirname(HERE))   # the repository
BUILD = os.environ.get('BUILD_DIR') or os.path.join(HERE, 'build')
TEST = os.environ.get('SITE_TEST') == '1'                             # the test site (deploy/test.sh)
# The Villagers site, peoplesweb.org/villagers (deploy/villagers.sh; Udi,
# 2026-11-25 00:19 UTC: "a version of the website in /villagers that includes
# only the contracts in this repo, and one paper, the Villagers paper.  and
# the Villagers contract in the south pole"): VILLAGERS_DIR names the
# contracts/ of a clone of EShapiro2/Villagers, each contract in NAME/contract.txt;
# the site shows those contracts alone, the globe upside down with the
# contract built on all the others at the south pole, and the Villagers paper
# alone.  It is served one level below the site's root, as the test site is.
# The Children site, peoplesweb.org/children (deploy/subsite.sh Children; Udi,
# 2026-11-29 01:16 UTC: "a children app at the south pole similar to
# villagers ... I want to see a complete website in the morning /children"),
# is built the same way from EShapiro2/Children, CHILDREN_DIR naming its
# contracts/.  SUB is the site's name, VILLAGERS the contracts/ it is built from.
# Each site is a sphere, and is named by its sphere's name, SPHERE: the heading
# above its contracts, its pages' titles and its link preview (Udi, 2026-11-29
# 09:42 UTC: "i want the title of the spheres on the webpage that is now:
# Grassroots Contracts to be Grassroots Sphere Villagers Sphere Childhood
# Sphere etc in the future").  The main site's is MAIN_SPHERE; a site below it
# names its own in 'sphere', and one that names none is '<SUB> Sphere'.
MAIN_SPHERE = 'Grassroots Sphere'
SUBSITES = {
    'Villagers': {'env': 'VILLAGERS_DIR', 'path': 'villagers', 'south': 'Villagers', 'sphere': 'Villagers Sphere',
                  'line': 'A grassroots contract for village digital life: the Villagers contract and every contract it extends.',
                  'alt': 'The Villagers contract and the contracts it extends on a sphere, Villagers at the south pole'},
    # Named the Childhood Sphere, at /childhood (Udi, 2026-11-29 09:03 UTC: "i would like the website name be Childhood
    # Sphere and address changed to /childhood"); /children redirects there (deploy/subsite.sh).
    'Children': {'env': 'CHILDREN_DIR', 'path': 'childhood', 'south': '', 'sphere': 'Childhood Sphere',
                 'line': 'Grassroots contracts for children, Child Rights by Design: the Children contracts and every contract they extend.',
                 'alt': 'The Children contracts and the contracts they extend on a sphere, {SOUTH} at the south pole'},
    # The two spheres of the Calculus, the abstract and the digital, each a contract in NAME/contract.txt and
    # NAME/logic-pragmas.txt of calculus/abstract and calculus/digital, printed by calculus/tools/spheres.py on the
    # branch spheres (Udi, 2026-12-18 19:01 UTC, to Maths #36: "I would like to develop the two spheres /abstract and
    # /digital on our website as a separate branch, and move it to main after all partners agree to it"; his "yes" of
    # 2026-12-19 05:18 UTC to building them on /next).  'alone': the site holds the sphere's contracts and no
    # other, and nothing of a contract's record of the cascade, which the branch does not print for them.
    'Abstract': {'env': 'ABSTRACT_DIR', 'path': 'abstract', 'south': '', 'sphere': 'Abstract Sphere', 'alone': True, 'paper': '',
                 'line': 'The abstract sphere of grassroots contracts: the contracts of the Grassroots Contracts Calculus, of persons and their acts.',
                 'alt': 'The contracts of the abstract sphere on a sphere'},
    'Digital': {'env': 'DIGITAL_DIR', 'path': 'digital', 'south': '', 'sphere': 'Digital Sphere', 'alone': True, 'paper': '',
                'line': 'The digital sphere of grassroots contracts: the contracts that realise the abstract sphere\'s on people\'s own devices.',
                'alt': 'The contracts of the digital sphere on a sphere'},
}
SUB = next((k for k, v in SUBSITES.items() if os.environ.get(v['env'])), '')
VILLAGERS = os.environ.get(SUBSITES[SUB]['env']) if SUB else ''
SPHERE = (SUBSITES[SUB].get('sphere') or f'{SUB} Sphere') if SUB else MAIN_SPHERE
ALONE = bool(SUB and SUBSITES[SUB].get('alone'))
if VILLAGERS:
    TEST = True
WORLDS, WWW = os.path.join(GLP, 'programs', 'vglp', 'cva', 'web_worlds'), os.path.join(BUILD, 'www')
sys.dont_write_bytecode = True
sys.path.insert(0, os.path.join(HERE, 'tools'))
from menu_spec import spec   # noqa: E402
from papers import BRANCH_ONLY, cite_of, foundational, key_of, load_state, paper_of  # noqa: E402
import directories  # noqa: E402
import certify  # noqa: E402

# The home of the test site is the abstract sphere, with four little spheres,
# Abstract, Digital, Childhood and Villagers, each of which opens its sphere
# (Udi, 2026-12-29 22:40 UTC: "on /next put a homepage with little spheres for
# alternatives, the initial one is abstract, but you have an option to switch to
# digital, childhood, villagers"; his "yes" of 22:44 UTC to the coordinator's
# points: the old contracts stay on the live site until the move, Childhood is
# built over the abstract sphere of the test site and Villagers over the digital
# one, and each is not shown, in revision, where a contract that they share
# differs).  Each sphere is built by this file, into BUILD/sphere-<path>:
# the abstract one is /next itself and /next/abstract, the others are below it.
# CHILDREN_REPO is a clone of EShapiro2/Children, on the server the one that
# deploy/subsite.sh keeps for the live /childhood, with its paper's PDF.
CHILDREN_REPO = os.environ.get('CHILDREN_REPO') or '/var/lib/glp/childhood/src/git/Children'
# The contracts of Villagers for /next are of the branch VILLAGERS_BRANCH of GLP,
# which tools/publish.py of EShapiro2/Villagers prints from its commit under
# review; the clone that deploy/subsite.sh keeps has those of the live site.
# VILLAGERS_REPO names a directory with contracts/, in place of the branch.
VILLAGERS_REPO, VILLAGERS_BRANCH = os.environ.get('VILLAGERS_REPO') or '', 'villagers-sphere'
# What the main site is, the word of deploy/home: 'now', the contracts of programs/, as until the switch; 'spheres', the
# home of the spheres, as on /next; or 'before', the copy that deploy/sweep.sh kept of the site as it was before the
# switch, which this build does not touch (Udi, 2026-12-31 13:34 UTC: "yes", to /next becoming the main website when
# the revised Calculus, IVMAT and Childhood are approved and their code is on main).
with open(os.path.join(HERE, 'deploy', 'home'), encoding='utf-8') as f:
    HOME = f.read().strip()
if HOME not in ('now', 'spheres', 'before'):
    raise SystemExit(f'deploy/home has {HOME!r}, and not now, spheres or before')
# The spheres that the main site does not open yet, with what their little spheres say: Villagers until Udi approves its paper.
LIVE_HELD = {'villagers': 'in revision'}
LITTLE = [('Abstract', 'abstract'), ('Digital', 'digital'), ('Childhood', 'childhood'), ('Villagers', 'villagers')]


def _git(*a):
    return subprocess.run(['git', '-C', GLP, *a], capture_output=True, text=True, errors='replace')


def villagers_repo():
    """A directory with the contracts/ of Villagers: VILLAGERS_REPO, or a clone of the branch, or '' where it is not to be had."""
    if VILLAGERS_REPO:
        return VILLAGERS_REPO
    d = os.path.join(BUILD, 'villagers')
    r = subprocess.run(['git', 'clone', '-q', '--depth', '1', '--branch', VILLAGERS_BRANCH, 'https://github.com/EShapiro2/GLP.git', d], capture_output=True, text=True)
    return '' if r.returncode else d


def sphere_fault(k, repo, base):
    """Why the site k of a repository is not built over this tree's sphere base, abstract or digital, or ''.  contracts/MASTER.txt of
    the repository names the commit of the spheres that its contracts are printed on; each contract that the two spheres share is to
    be the same there and here."""
    cs = os.path.join(repo, 'contracts')
    if not os.path.exists(os.path.join(cs, 'MASTER.txt')):
        return 'there is no clone of its repository at ' + repo
    m = re.search(rf'calculus/{base} at ([0-9a-f]{{40}})', read(os.path.join(cs, 'MASTER.txt')))
    if not m:
        return f'contracts/MASTER.txt names no commit of calculus/{base}'
    if _git('cat-file', '-e', m.group(1) + '^{commit}').returncode and _git('fetch', '-q', '--depth', '1', 'https://github.com/EShapiro2/GLP.git', m.group(1)).returncode:
        return 'the commit of contracts/MASTER.txt, ' + m.group(1)[:9] + ', is not to be had'
    own = {n for n in os.listdir(cs) if os.path.isdir(os.path.join(cs, n))}
    both = sorted(own & set(os.listdir(os.path.join(GLP, 'calculus', base))))
    if both:
        return 'it has a copy of its own of ' + ', '.join(both)
    env = {e: v for e, v in os.environ.items() if e not in [x['env'] for x in SUBSITES.values()]}
    env.update({SUBSITES[k]['env']: cs, 'SHARED_ONLY': '1'})
    r = subprocess.run([sys.executable, '-I', os.path.abspath(__file__)], env={**env, 'GLP_ROOT': GLP, 'BUILD_DIR': os.path.join(BUILD, 'shared')}, capture_output=True, text=True)
    if r.returncode:
        return 'its contracts are not read: ' + (r.stderr.strip().splitlines() or ['?'])[-1]
    differ = [n for n in r.stdout.split() if _git('diff', '--quiet', m.group(1), 'HEAD', '--', f'calculus/{base}/' + n).returncode]
    return f"{', '.join(differ)} changed since {m.group(1)[:9]}, on which its contracts are printed" if differ else ''


def little_spheres(fault):
    return json.dumps([{'name': n, 'path': p, 'state': 'in revision' if fault.get(p) else ''} for n, p in LITTLE])


def spheres_home():
    """Builds the site whose home is the abstract sphere, the test site or the main one.  Below the main one deploy/subsite.sh builds Childhood, at each push to its repository too, and deploy/villagers.sh Villagers."""
    shutil.rmtree(BUILD, ignore_errors=True)
    repo = {'childhood': CHILDREN_REPO, 'villagers': villagers_repo() if TEST else ''}
    fault = {'childhood': sphere_fault('Children', repo['childhood'], 'abstract'), 'villagers': sphere_fault('Villagers', repo['villagers'], 'digital') if TEST else LIVE_HELD['villagers']}
    little = little_spheres(fault)

    def one(k, **more):
        env = {e: v for e, v in os.environ.items() if e not in [x['env'] for x in SUBSITES.values()] + ['PAPERS_DIR']}
        out = os.path.join(BUILD, 'sphere-' + SUBSITES[k]['path'])
        env.update({'BUILD_DIR': out, 'CERTIFY': '0', 'GLP_ROOT': GLP, 'LITTLE_SPHERES': little, **more})
        subprocess.run([sys.executable, '-I', os.path.abspath(__file__)], env=env, check=True)
        return os.path.join(out, 'www')
    here = {'PAPERS_DIR': os.environ['PAPERS_DIR']} if os.environ.get('PAPERS_DIR') else {}
    www = os.path.join(BUILD, 'www')
    home = one('Abstract', ABSTRACT_DIR=os.path.join(GLP, 'calculus', 'abstract'), SITE_LISTS='1', **here)
    shutil.copytree(home, www)
    # The same pages at /next/abstract, where they were until 2026-12-29, for the links to them; the PDFs once.
    shutil.copytree(home, os.path.join(www, 'abstract'), ignore=shutil.ignore_patterns('papers'))
    p = os.path.join(www, 'abstract', 'data.js')
    t = read(p).replace('"papers/', '"../papers/')
    with open(p, 'w', encoding='utf-8') as f:
        f.write(t)
    shutil.copytree(one('Digital', DIGITAL_DIR=os.path.join(GLP, 'calculus', 'digital')), os.path.join(www, 'digital'))
    for k, p in (('Children', 'childhood'), ('Villagers', 'villagers')):
        if fault[p]:
            print(p + ': not shown, in revision: ' + fault[p])
            continue
        if not TEST:
            continue
        # The paper's PDF, on the server, is that of the clone that deploy/subsite.sh keeps for the live site of the same path.
        pp = os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(CHILDREN_REPO))), 'papers') if p == 'childhood' else f'/var/lib/glp/{p}/papers'
        shutil.copytree(one(k, **{SUBSITES[k]['env']: os.path.join(repo[p], 'contracts')}, **({'PAPERS_DIR': pp} if os.path.exists(os.path.join(pp, k + '.pdf')) else {})),
                        os.path.join(www, p))


# Where the home of the spheres sends a link to a contract that it does not hold (web/index.html, route): each contract of the digital sphere to its page there, and these four of the site before the spheres, by the head of calculus/SPHERES.txt: the sphere, the contract, and the line that its page shows.
MOVED = {'Knowledge': ('', 'Identity', 'Identity is held in place of Knowledge.'), 'Forwarding': ('', 'Signing', 'Signing is held in place of Forwarding.'),
         'Children': ('childhood', 'Children', ''), 'Secure-Friendship': ('', 'Friendship', 'Secure Friendship waits for the paper Securing People and their Machines.')}


def moved():
    here = {c['id'] for c in contracts}
    d = os.path.join(GLP, 'calculus', 'digital')
    out = {n: ['digital', n, ''] for n in sorted(os.listdir(d)) if n not in here and os.path.exists(os.path.join(d, n, 'contract.txt'))}
    for n, (s, to, line) in MOVED.items():
        if n not in here and n not in out:
            if not s and to not in here:
                raise SystemExit(f'MOVED: the home page has no {to}, for {n}')
            out[n] = [s, to, line]
    return out


LAYERS = [('schemas', 'schemas.txt'), ('verdict', 'verdict.txt'), ('vmat', 'vmat.tex'),
          ('platform', 'platform.vglp'), ('glp', 'platform.glp')]


def read(p):
    with open(p, encoding='utf-8') as f:
        return f.read()


if HOME == 'before' and not TEST and not SUB:
    print('the main site is the copy kept before the switch (deploy/home), and is not built')
    sys.exit()
if (TEST or HOME == 'spheres') and not SUB and os.path.isdir(os.path.join(GLP, 'calculus', 'abstract')):
    spheres_home()
    sys.exit()
# The main site's Childhood, after the switch, has the little spheres too, and is built only over the abstract sphere of its MASTER.txt.
if HOME == 'spheres' and SUB == 'Children' and not os.environ.get('LITTLE_SPHERES') and not os.environ.get('SHARED_ONLY'):
    _f = sphere_fault('Children', os.path.dirname(VILLAGERS.rstrip('/')), 'abstract')
    if _f:
        raise SystemExit('childhood: in revision, and stays as it was: ' + _f)
    os.environ['LITTLE_SPHERES'] = little_spheres(LIVE_HELD)


def split_top(s):
    out, depth, buf = [], 0, ''
    for ch in s:
        if ch in '([': depth += 1
        if ch in ')]': depth -= 1
        if ch == ',' and depth == 0:
            out.append(buf.strip()); buf = ''; continue
        buf += ch
    if buf.strip(): out.append(buf.strip())
    return out


def not_compiled(text):
    """The compiler's reasons for printing no platform, as cascade.sh writes
    them into platform.vglp: each reason once, with the speech acts it names
    on the '%% the schema...(name...)' line after it."""
    reasons, last = {}, None
    for l in text.split('\n'):
        if not l.startswith('%% ') or l.startswith('%% not compiled'):
            continue
        l = l[3:].strip()
        m = re.match(r'^the schema[^(]*\(([a-z_0-9]+)', l)
        if m and last is not None:
            if m.group(1) not in reasons[last]:
                reasons[last].append(m.group(1))
            continue
        m = re.match(r'^(.*?):\s*\(([a-z_0-9]+)\)\s*$', l)
        last = (m.group(1) if m else l).rstrip(':').strip()
        reasons.setdefault(last, [])
        if m and m.group(2) not in reasons[last]:
            reasons[last].append(m.group(2))
    return [r + (f" ({', '.join(ns)})" if ns else '') for r, ns in reasons.items()]


def parse_rules(text):
    """schemas.txt in the form cascade.sh prints since 2026-11: each speech act
    'name: heads <-' and, indented, its body, ending 'guarded by Alice, Bob'
    where it is guarded.  A head 'not A' removes A; every other head adds."""
    header, out, cur = [], [], None
    for line in text.split('\n'):
        if not line.strip():
            cur = None
            continue
        m = re.match(r'^([a-z_0-9]+): (.*?)\s*<-\s*$', line)
        if m:
            heads = split_top(m.group(2))
            cur = {'name': m.group(1), 'head': f"{m.group(1)}: {m.group(2)}", 'form': 'rule',
                   'adds': [h for h in heads if not h.startswith('not ')],
                   'removes': [h[4:] for h in heads if h.startswith('not ')],
                   'body': '', 'needs': [], 'guarded': [], 'guard': ''}
            out.append(cur)
        elif cur is not None and line.startswith(' '):
            cur['body'] += ' ' + line.strip()
            body, _, g = cur['body'].strip().rpartition(' guarded by ')
            if not body:
                body, g = cur['body'].strip(), ''
            cur['needs'] = split_top(body)
            cur['guarded'] = split_top(g)
            cur['guard'] = g.strip()
        else:
            header.append(line.strip())
    return header, out


# A label is a contract's name, a colon and a clause's number: 'GSG:1',
# 'Community Bank:1', "Workers' Cooperative:2" (calculus/NAMES.txt); an act
# that a later contract's clause changes has the labels of both, joined by
# '+', 'Booking:1+Tennis Courts:1' (Audit #4, ticket 138: until 2026-11-25
# such acts were left out).
LABEL = r"[A-Z][A-Za-z' -]*?:\d+"
CALC_LINE = re.compile(r"^(" + LABEL + r"(?:\+" + LABEL + r")*) (\S) (.*)$")


def parse_calculus(text):
    """The schemas as the Calculus's tools print them (schemas.txt and
    full-schemas.txt of a contract adopted from the Calculus): a line for each
    speech act, 'GSG:1 ○ Befriend: heads <- body guarded by Alice, Bob.',
    labelled by the contract and clause it is from, a head or a body atom
    '~A' its negation; a line 'GSG:1 ○ | ...' is the clause's prose, and the
    lines with no label, the title and the Logic pragmas, are the header."""
    header, out = [], []
    for line in text.split('\n'):
        if not line.strip():
            continue
        m = CALC_LINE.match(line)
        if not m:
            header.append(line.strip())
            continue
        rest = m.group(3)
        labels = [(n, int(k)) for n, k in (x.rsplit(':', 1) for x in m.group(1).split('+'))]
        r = re.match(r'^([^|:][^:]*): (.*?)\s*<-\s*(.*?)\.?$', rest)
        if rest.startswith('|') or not r:
            continue
        body, sep, g = r.group(3).rpartition('guarded by ')
        if not sep:
            body, g = r.group(3), ''
        heads, needs = split_top(r.group(2)), split_top(body)
        out.append({'name': r.group(1), 'head': f"{r.group(1)}: {r.group(2)}", 'form': 'rule',
                    'origin': file_of(labels[0][0]), 'clause': labels[0][1],
                    'labels': [f"{n}:{k}" for n, k in labels], 'by': [file_of(n) for n, _ in labels],
                    'adds': [h for h in heads if not h.startswith('~')],
                    'removes': [h[1:] for h in heads if h.startswith('~')],
                    'body': body.strip(), 'needs': ['not ' + n[1:] if n.startswith('~') else n for n in needs],
                    'guarded': split_top(g), 'guard': g.strip()})
    return header, out


def parse_schemas(path):
    """schemas.txt, as cascade.sh prints it, into heads and roles: the form
    by roles of the records before 2026-11, or the form by rules since; and,
    of a contract adopted from the Calculus, the Calculus's form, read from
    full-schemas.txt beside it where it is, which has the acts of the
    contracts it is written from, each labelled by its origin."""
    full = os.path.join(os.path.dirname(path), 'full-schemas.txt')
    for q in (full, path):
        if os.path.exists(q) and any(CALC_LINE.match(l) for l in read(q).split('\n')):
            return parse_calculus(read(q))
    if not os.path.exists(path): return [], []
    if re.search(r'^[a-z_0-9]+: .*<-\s*$', read(path), re.M):
        return parse_rules(read(path))
    header, out, cur = [], [], None
    for line in read(path).split('\n'):
        if not line.strip(): continue
        if line.startswith('    at '):
            m = re.match(r'    at (.+?): (.*)$', line)
            r = {'role': m.group(1), 'need': [], 'not': [], 'add': [], 'del': []}
            for it in split_top(m.group(2)):
                if it.startswith('not '): r['not'].append(it[4:])
                elif it.startswith('+'): r['add'].append(it[1:])
                elif it.startswith('-'): r['del'].append(it[1:])
                else: r['need'].append(it)
            cur['roles'].append(r)
        elif re.match(r'^[a-z_0-9]+\(', line):
            m = re.match(r'^([a-z_0-9]+)\((.*?)\)(?: \| (.*?))? :$', line)
            roles, _, vars_ = m.group(2).partition(';')
            cur = {'name': m.group(1), 'head': line[:-2], 'constraint': m.group(3) or '', 'form': 'roles',
                   'parties': split_top(roles), 'vars': [x.strip() for x in vars_.split(',') if x.strip()],
                   'roles': []}
            out.append(cur)
        else:
            header.append(line.strip())
    return header, out


def contract_text(path):
    """A NAME.txt: its % lines, title, the declaration of its names, clauses, pragmas."""
    lines = read(path).split('\n')
    meta = [l for l in lines if l.startswith('%')]
    body = [l for l in lines if l.strip() and not l.startswith('%')]
    # A title line is 'NAME: the name in full', or, where the name is the
    # whole title, the name alone: 'Notes' (Calculus #8, 2026-11-16).
    name, title = body[0].split(': ', 1) if ': ' in body[0] else (body[0].strip(), body[0].strip())
    shown, name = name, file_of(name)
    # The pragmas follow the clauses.  A contract adopted from the Calculus
    # (calculus/MIGRATION.md) has its Logic pragmas after its clauses, under
    # 'Logic pragmas', and its Interface pragmas after them; an earlier text
    # has them under 'Pragmas', or under 'Interface pragmas' and
    # 'Implementation pragmas', their two kinds (GSC's Section 2;
    # Coordination, to_all 2026-11-07 22:13 UTC), the headings kept among them.
    heads = ('Pragmas', 'Interface pragmas', 'Implementation pragmas')
    box = next((i for i, l in enumerate(body) if l.strip() in heads + ('Logic pragmas',)), len(body))
    end = next((i for i, l in enumerate(body) if l.strip() in heads), len(body))
    clauses, preamble = [], []
    for l in body[1:box]:
        # A clause's title ends with a full stop, or, in the Calculus's text,
        # where the title is the clause's act, with a colon; 'sep' keeps
        # which, so the page prints the clause as it is written.
        m = re.match(r'(\d+)\. (\S) (.+?)([.:])\s+(.*)$', l)
        if m:
            clauses.append({'n': int(m.group(1)), 'mod': m.group(2), 'name': m.group(3), 'sep': m.group(4), 'text': m.group(5)})
        elif not clauses:
            # Every line of the box before its clauses, in its order: the
            # extension line, the definitions that are part of the contract
            # and the declaration of its names, whichever comes first (style
            # guide, 23 and 36; Udi, 2026-11-09, to GO #2).
            preamble.append(l.strip())
    return {'id': name, 'name': shown, 'title': title, 'preamble': '\n'.join(preamble), 'clauses': clauses,
            'pragmas': [l for l in body[end:] if l.strip() != 'Pragmas'], 'logic': body[box:end], 'meta': meta}


# The names of the contracts (calculus/NAMES.txt, Calculus #8, Udi approving
# the names, 2026-11-16): a contract's name is its title line, one plain word
# or two, 'Community Bank'; its file name is the name with a hyphen for each
# space and no apostrophe, 'Community-Bank', which names its files, its
# record cascade/NAME/ and, here, its page.  A reader knows a name as one of
# the known names and nothing else, matched longest first.  The site shows
# the name and writes paths and addresses by the file name; it takes each
# name from the contract's title line, and reads no table of names.  The keys
# of web/about.json are file names.
def file_of(name):
    return name.replace("'", '').replace(' ', '-')

# Every contract's text, wherever its owner keeps it: programs/**/NAME.txt.
texts = {}
for d, _, fs in os.walk(os.path.join(GLP, 'programs')):
    for f in fs:
        if f.endswith('.txt') and f[:-4] == f[:-4].strip() and re.fullmatch(r'[A-Z][A-Za-z]*(?:-[A-Za-z]+)*', f[:-4]):
            p = os.path.join(d, f)
            first = next((l for l in read(p).split('\n') if l.strip() and not l.startswith('%')), '')
            if first.startswith(f[:-4] + ': ') or file_of(first.strip()) == f[:-4]:
                texts[f[:-4]] = p

# The Villagers site's contracts: contracts/NAME/contract.txt of the Villagers repository, beside
# every contract of programs/, of which the site keeps those they inherit from (KEEP, below).
VILL = set()
MAIN_TEXTS = dict(texts)
if ALONE:
    texts = {}
if VILLAGERS:
    for f in sorted(os.listdir(VILLAGERS)):
        if os.path.exists(os.path.join(VILLAGERS, f, 'contract.txt')):
            texts[f] = os.path.join(VILLAGERS, f, 'contract.txt')
            VILL.add(f)
# Where the repository's contracts/MASTER.txt says that its contracts are
# printed on calculus/abstract, as the Children repository's does, or on
# calculus/digital, as the Villagers repository's, the contracts they inherit
# from are those of that sphere, OVER, Identity, Acquaintance and Ward among
# them, and not those of programs/ (ChatGPT's review of 2026-12-27 of the
# Children contracts, through Code T49).
BASES = set()
RELATIONS_OF_LINE = ('inherits from', 'is a subcontract of', 'extends', 'restricts', 'instantiates', 'unites', 'renames', 'composes', 'lifts', 'weakens', 'augments', 'strengthens', 'relaxes', 'amends')
_master = os.path.join(VILLAGERS or '', 'MASTER.txt')
_over = re.search(r'calculus/(abstract|digital) at ', read(_master)) if VILLAGERS and not ALONE and os.path.exists(_master) else None
OVER = SUBSITES[SUB]['path'] if ALONE else _over.group(1) if _over else ''
_abs = os.path.join(GLP, 'calculus', OVER)
if _over and os.path.isdir(_abs):
    for f in sorted(os.listdir(_abs)):
        if f not in VILL and os.path.exists(os.path.join(_abs, f, 'contract.txt')):
            texts[f] = os.path.join(_abs, f, 'contract.txt')
            BASES.add(f)
# On the live site a contract of programs/ may be written from a contract that
# programs/ has no text of, as 'DAO is a subcontract of Acquaintance.': the
# abstract sphere has its one text.  So the site takes from there each such
# contract, and each that calculus/SPHERES.txt gives to main and main no
# longer holds, as Warded Groups (the branch new-cascade, 2026-12-30).
_sph = os.path.join(GLP, 'calculus', 'SPHERES.txt')
if not VILLAGERS and not ALONE and os.path.exists(_sph):
    _there = {file_of(m.group(1)): m.group(1) for m in re.finditer(r'^([^|\n]+?) \| abstract \| ', read(_sph), re.M)
              if os.path.exists(os.path.join(GLP, 'calculus', 'abstract', file_of(m.group(1)), 'contract.txt'))}
    _first = re.compile(r'^\S.*? (?:' + '|'.join(RELATIONS_OF_LINE) + r')\b[^.]*', re.M)
    want = {file_of(m.group(1)) for m in re.finditer(r'^([^|\n]+?) \| abstract \| main\s*$', read(_sph), re.M)} - set(texts)
    todo = list(texts) + sorted(want & set(_there))
    while todo:
        n = todo.pop()
        if n not in texts:
            texts[n] = os.path.join(GLP, 'calculus', 'abstract', n, 'contract.txt')
            BASES.add(n)
        title, *rest = [l for l in read(texts[n]).split('\n') if l.strip() and not l.startswith('%')]
        line = next((l for l in rest[:3] if l.startswith(title.split(': ')[0] + ' ') and _first.match(l)), '')
        todo += [f for f, x in _there.items() if f not in texts and re.search(r'(?<![A-Za-z])' + re.escape(x) + r'(?![A-Za-z])', re.sub(r'\([^()]*\)', '', line))]

# The owners, as cascade.sh's table names them; else the first word of the % Owner line.
owners = {}
for m in re.finditer(r'^#\s+[a-z]+\s+([A-Z][A-Za-z]*)\s+(\S+)\s+programs/', read(os.path.join(GLP, 'cascade.sh')), re.M):
    owners[m.group(1)] = m.group(2)
# Its branches name the directory of a contract's owner: the owner of a contract that has its text in calculus/abstract only.
# They name its paper's repository too, for a contract whose % Owner line names no paper.
PAPER_AT = {}
for m in re.finditer(r'FILE=([A-Z][A-Za-z-]*);\s+OWNER="([^"$]+)";(?:\s+PAPER="[^"$]*/([A-Za-z0-9_-]+)")?', read(os.path.join(GLP, 'cascade.sh'))):
    PAPER_AT[m.group(1)] = m.group(3) or ''
    if m.group(1) not in MAIN_TEXTS:
        owners.setdefault(m.group(1), next((w for d, w, *_ in sorted(directories.DIRECTORIES, key=lambda x: -len(x[0])) if (m.group(2) + '/').startswith(d + '/')), ''))


# The six relations of the Calculus (calculus/README.md, The relations):
# extends, restricts, strengthens, relaxes (the sixth, Calculus #8,
# 2026-11-16), instantiates and composes, the last read
# apart below; implements is GSC's, and amends stands while a text in force
# states it.
RELATIONS = ('extends', 'restricts', 'strengthens', 'relaxes', 'amends', 'implements', 'instantiates',
             # The Calculus's words since 2026-11-24 (calculus/contracts): a
             # contract unites, renames or lifts others, and weakens or
             # augments what it extends (Website #6).
             'unites', 'renames', 'lifts', 'weakens', 'augments',
             # 'Villagers inherits from Village Life and ...' (the Villagers
             # repository since 2026-11-24, Calculus item 71).
             'inherits',
             # 'Auction is a subcontract of Local Overlay.' (the branch spheres,
             # 19e75aaf6, 2026-12-19; calculus/tools/expand.py, VERBS).
             'is a subcontract of')
# The Calculus's operations: of its verbs (calculus/tools/expand.py, VERBS),
# in their order, those the Calculus's own contracts state in their first
# lines (calculus/contracts/NAME/contract.txt, line 2), so the globe's key is
# the Calculus's and never falls behind it (Udi, 2026-11-25: "arrow legends in
# the globes not aligned with operations in Calculus, please revise").
_VERBS = ast.literal_eval(re.search(r'^VERBS = (\([^)]*\))', open(os.path.join(GLP, 'calculus', 'tools', 'expand.py')).read(), re.M).group(1))
_FIRST = ' '.join((open(os.path.join(GLP, 'calculus', 'contracts', d, 'contract.txt')).read().split('\n') + ['', ''])[1]
                  for d in sorted(os.listdir(os.path.join(GLP, 'calculus', 'contracts')))
                  if os.path.exists(os.path.join(GLP, 'calculus', 'contracts', d, 'contract.txt')))
OPERATIONS = [v for v in _VERBS if re.search(r'\b' + v + r'\b', _FIRST)]


NAMEID, NAMES_RE = {}, [None]


def names_in(text, possessive=False):
    """The contracts a text names, by their file names, in its order: a name
    is one of the known names and nothing else, matched longest first
    (calculus/NAMES.txt), so 'Community Bank restricts Bank and extends
    Coins' names three; with possessive, a name followed by 's is an owner
    and not a contract named."""
    if NAMES_RE[0] is None:
        NAMES_RE[0] = re.compile(r"(?<![A-Za-z])(" + '|'.join(re.escape(x) for x in sorted(NAMEID, key=len, reverse=True)) + r")(?![A-Za-z])" )
    out = []
    for m in NAMES_RE[0].finditer(text):
        if possessive and text[m.end():m.end() + 2] in ("'s", '\u2019s'):
            continue
        out.append(NAMEID[m.group(1)])
    return out


def extends_of(c, lines):
    """The relation a contract states and the contracts it relates to: the box's own first line, 'NAME amends GSN and GFP (cite).' (style guide, 36; GSC, Section 8), wherever it stands among the text's lines, or failing it the same sentence in a % line (DGC's); failing both, the % Extends or % Restricts line, its first sentence, less the contracts named only 'through' another."""
    # The sentence is read to its full stop, each reference in parentheses
    # skipped, wherever it stands: 'GNL extends GNO, GDO (GRH, ...) and REC.'
    # extends REC too (style guide, 36; GO #4, 2026-11-10).
    rel = re.compile(r'(?<![A-Za-z])' + re.escape(c['name']) + r' (' + '|'.join(RELATIONS + ('composes',)) + r')\b([^.]+)')
    for l in [l for l in lines if not l.startswith('%')] + [l for l in lines if l.startswith('%')]:
        m = rel.search(re.sub(r'\([^()]*\)', '', l))
        if m:
            # Each contract named takes the relation written before it: 'GAI
            # extends GnW and amends GFP' is two relations, one to each.
            # After 'instantiates X', a relation that names no contract is the
            # contract's relation to its instance of X ('CSSN instantiates GSNW
            # ... and restricts and extends it'), or, after 'composes it with
            # Y', to that composition ('GAI instantiates GnW, composes it with
            # GFP and restricts the composition'), each checked on its own
            # (GSC #16, 2026-11-11 19:45 UTC, from GSC's Section 9).
            c['relation'], c['rels'], cur = m.group(1), {}, m.group(1)
            # rels_all: every relation the line states to each contract, in
            # its order, 'GDO-L extends and strengthens GDO' two; the globe
            # draws an arrow of two relations split along its length.
            c['rels_all'] = {}
            c['rels_of'], inst, comp, pend = [], None, None, []
            for part in re.split(r'\b(' + '|'.join(RELATIONS + ('composes',)) + r')\b', m.group(2)):
                if part in RELATIONS + ('composes',):
                    cur = part
                    continue
                named = [t for t in names_in(part) if t != c['id']]
                # 'GDC extends and restricts GC': the contract named takes the
                # first of the relations written before it.
                first = pend[0] if pend and not (inst or comp) else cur
                for t in named:
                    c['rels'].setdefault(t, first)
                    for r in (pend if not (inst or comp) else []) + [cur]:
                        if r not in c['rels_all'].setdefault(t, []):
                            c['rels_all'][t].append(r)
                    if cur == 'instantiates':
                        inst = inst or t
                    if cur == 'composes':
                        comp = comp or inst or t
                pend = [] if named else pend + [cur]
                # 'AI Agents unites a renaming of Guardians and Forwarding, and
                # extends and augments the union': a relation that names no
                # contract, where there is no instance or composition, is to
                # what the line made of the contracts named before it, and so
                # to each of them (Udi, 2026-11-25).
                if not named and not (inst or comp) and c['rels_all'] and re.search(r'\b(it|them|the)\b', part):
                    for t in c['rels_all']:
                        for r in pend[:-1]:
                            if r not in c['rels_all'][t]:
                                c['rels_all'][t].append(r)
                        if cur not in c['rels_all'][t]:
                            c['rels_all'][t].append(cur)
                # 'GAS composes GPD with GSV, restricts the composition, and
                # extends it': a composition with no instance, named by the
                # first contract composed (GSC's Section 2, GSC 220151a).
                if not named and (inst or comp) and cur not in ('instantiates', 'composes'):
                    of = 'composition' if comp else 'instance'
                    if not any(x['rel'] == cur for x in c['rels_of']):
                        c['rels_of'].append({'rel': cur, 'of': of, 'base': inst or comp})
            return list(c['rels'])
    line = next((l for l in c['meta'] if l.startswith('% Extends:') or l.startswith('% Restricts:')), '% Extends:')
    c['relation'] = 'restricts' if line.startswith('% Restricts:') else 'extends'
    first = re.split(r'\.\s{2}', line.split(':', 1)[1].strip())[0]
    named = []
    for part in first.split(';'):   # each part names some contracts, then perhaps 'through it' their own
        # a name followed by 's is an owner (GAI's), not a contract extended
        named += names_in(re.split(r'\bthrough\b|\bfactored\b', part)[0], possessive=True)
    found = [t for t in dict.fromkeys(named) if t in texts and t != c['id']]
    c['rels'] = {t: c['relation'] for t in found}
    return found


cat = {n: contract_text(p) for n, p in texts.items()}
# A sphere's contract has its Logic pragmas in a file of their own beside it,
# its title line first (calculus/tools/spheres.py).
for n in BASES:
    # Its owner and its paper are those of the contract of its name on main.
    cat[n]['meta'] = contract_text(MAIN_TEXTS[n])['meta'] if n in MAIN_TEXTS else ['% Owner: ' + owners[n]] if owners.get(n) else []
if ALONE or BASES:
    for n in cat if ALONE else BASES | VILL:
        lp = os.path.join(os.path.dirname(texts[n]), 'logic-pragmas.txt')
        if os.path.exists(lp):
            ls = [l for l in read(lp).split('\n') if l.strip() and not l.startswith('%')]
            cat[n]['logic'] = ['Logic pragmas'] + ls[1:]
        # and its Interface and Implementation pragmas in files of their own,
        # each with its title line and its heading line first (audit 334).
        # A repository's contract may have some in its contract.txt too, as
        # its Look line: those stay, first.
        cat[n]['pragmas'] = list(cat[n].get('pragmas') or []) if n in VILL else []
        for f, h in (('interface-pragmas.txt', 'Interface pragmas'), ('implementation-pragmas.txt', 'Implementation pragmas')):
            fp = os.path.join(os.path.dirname(texts[n]), f)
            if os.path.exists(fp):
                ls = [l for l in read(fp).split('\n') if l.strip() and not l.startswith('%')]
                had = cat[n]['pragmas']
                new = [l for l in ls[1:] if l.strip().rstrip('.') != h and l not in had]
                at = had.index(h) + 1 if h in had else 0
                end = next((i for i in range(at, len(had)) if had[i] in ('Interface pragmas', 'Implementation pragmas')), len(had)) if at else len(had)
                cat[n]['pragmas'] = had[:end] + ([] if at else [h]) + new + had[end:]
# A Digital X of the digital sphere shows its first line, 'Digital X
# inherits X, and is a subcontract of Digital P.', and its own clauses only,
# as its contract.txt in calculus/digital has them, with X's name linked to
# X's page on the abstract sphere; X's text is not repeated (Udi, 2026-12-21
# 11:52 UTC, in the project chat, through the coordinator: "yes"; until then,
# from 2026-12-20 18:39 UTC, the page showed X's text too).
INHERITS_X = re.compile(r'^(Digital (.+?)) inherits \2(?=[,.])')
if OVER == 'digital':
    for n, c in cat.items():
        m = INHERITS_X.match(c['preamble'])
        if m and os.path.exists(os.path.join(GLP, 'calculus', 'abstract', file_of(m.group(2)), 'contract.txt')):
            c['textOf'], c['textOfName'] = file_of(m.group(2)), m.group(2)
NAMEID.update({c['name']: n for n, c in cat.items()})
for c in cat.values():
    # 'inherits X' names a contract of the abstract sphere, which the digital
    # sphere does not hold; the relation after it is to Digital P.
    c['extends'] = extends_of(c, [re.sub(r'^(Digital (.+?)) inherits \2(?: \([^()]*\))?, and ', r'\1 ', l) for l in read(texts[c['id']]).split('\n')] if OVER == 'digital' else read(texts[c['id']]).split('\n'))
    own = next((l for l in c['meta'] if l.startswith('% Owner:')), '% Owner: ')
    c['owner'] = re.sub(r'[^A-Za-z].*$', '', own[len('% Owner:'):].strip()) or owners.get(c['id'], '')
    if c['id'] in VILL:
        c['owner'] = SUB
    # A sphere's contract is owned by the owner of the contract of the same
    # name on main (calculus/SPHERES.txt names it by that name), and by no
    # one the site names where main has none.
    if ALONE:
        mt = MAIN_TEXTS.get(c['id'])
        mo = next((l for l in read(mt).split('\n') if l.startswith('% Owner:')), '% Owner: ') if mt else '% Owner: '
        c['owner'] = (re.sub(r'[^A-Za-z].*$', '', mo[len('% Owner:'):].strip()) or owners.get(c['id'], '')) if mt else owners.get(c['id'], '')
    c['source'] = 'example' if c['meta'] and re.search(r'an (example|experimental) contract', c['meta'][0]) else 'paper'

def has_platform(n):
    p = os.path.join(GLP, 'cascade', n, 'platform.vglp')
    # Four records hold the compiler's refusal, '%% not compiled(...)', where a
    # pragma is missing: no platform, no live world.
    return os.path.exists(p) and 'exported procedure agent(' in read(p)


compiled = [] if ALONE else sorted(n for n in os.listdir(os.path.join(GLP, 'cascade')) if has_platform(n) and n in cat)


def ancestors0(cid, seen=None):
    seen = set() if seen is None else seen
    for p in cat[cid]['extends']:
        if p in cat and p not in seen:
            seen.add(p)
            ancestors0(p, seen)
    return seen


# The south pole of a site of a repository's contracts: the one SUBSITES
# names, else the repository's contract that no other of its contracts
# extends, the one with the most ancestors where there are several.
SOUTH = ''
if VILLAGERS:
    SOUTH = SUBSITES[SUB]['south'] if SUBSITES[SUB]['south'] in VILL else ''
    if not SOUTH:
        tops = [v for v in sorted(VILL) if not any(v in cat[w]['extends'] for w in VILL if w != v)]
        SOUTH = max(tops or sorted(VILL), key=lambda v: len(ancestors0(v) & VILL))
# The Villagers site keeps the Villagers repository's contracts and every
# contract they inherit from, directly or through others (Udi, 2026-11-25
# 01:07 UTC: "it should include all contracts villagers inherit from, and show
# both terse and full contracts").
KEEP = set(cat)
if VILLAGERS:
    KEEP = set(VILL)
    for v in VILL:
        KEEP |= ancestors0(v)
    compiled = [n for n in compiled if n in KEEP]
# The test site writes no world: its apps are the live server's, so a contract
# is live there where the live build made its world.
# The live build's worlds are in the live clone, LIVE_WORLDS, which
# deploy/test.sh names, since the test site builds its own tree, which has
# none (Website #6, 2026-11-24: /next said "0 run as apps").
if TEST:
    WORLDS = os.environ.get('LIVE_WORLDS') or WORLDS
    compiled = [n for n in compiled if os.path.exists(os.path.join(WORLDS, f'live_{n.lower()}', 'platform.vglp'))]

# The contracts of its sphere that the site of a repository shows (sphere_fault, above).
if os.environ.get('SHARED_ONLY'):
    print(*sorted(BASES & KEEP))
    sys.exit()

shutil.rmtree(BUILD, ignore_errors=True)
os.makedirs(os.path.join(WWW, 'specs'))
if not TEST:
    # The apps of the spheres are tools/print_apps.py's, and stay.
    for d in os.listdir(WORLDS) if os.path.isdir(WORLDS) else []:
        if d.startswith('live_') and not d.startswith('live_sphere-'):
            shutil.rmtree(os.path.join(WORLDS, d))
    os.makedirs(WORLDS, exist_ok=True)
    with open(os.path.join(WORLDS, '.gitignore'), 'w') as f:
        f.write('# Generated by servers/peoplesweb/tools/build.py, and rebuilt whole by it.\n*\n')

# The apps of the digital sphere (tools/print_apps.py): each whose program is there and is printed from the texts that calculus/ has now; what the compiler said where it printed none.
sphere_verdict, sphere_apps, sphere_refused = {}, {}, {}
if ALONE:
    from print_apps import dir_hash, sphere_hash  # noqa: E402
    _w = os.environ.get('LIVE_WORLDS') or WORLDS
    _v = json.loads(read(os.path.join(_w, 'verdicts.json'))).get(SUBSITES[SUB]['path'], {}) if os.path.exists(os.path.join(_w, 'verdicts.json')) else {}
    if _v.get('texts') == sphere_hash(SUBSITES[SUB]['path']):
        sphere_verdict = {n: re.sub('^syntactically grassroots$', 'syntactically_grassroots', v) for n, v in _v['verdicts'].items()}
    # An abstract contract's app is that of the digital contract that has its text.
    for n in sorted(VILL):
        k = n if SUB == 'Digital' else 'Digital-' + n
        w = os.path.join(_w, 'live_sphere-' + k.lower())
        if not os.path.exists(os.path.join(w, 'texts.json')):
            continue
        if any(not os.path.isdir(os.path.join(GLP, 'calculus', d)) or dir_hash(os.path.join(GLP, 'calculus', d)) != h for d, h in json.loads(read(os.path.join(w, 'texts.json'))).items()):
            print(f'{SUBSITES[SUB]["path"]}: the app of {n} is of an older text, and is not shown')
        elif os.path.exists(os.path.join(w, 'refused.txt')):
            sphere_refused[n] = read(os.path.join(w, 'refused.txt')).strip().split('\n')
        else:
            sphere_apps[n] = w
            if SUB == 'Digital':
                with open(os.path.join(WWW, 'specs', f'{n.lower()}.json'), 'w', encoding='utf-8') as f:
                    json.dump({'id': n, 'title': cat[n]['title'], 'site': True, 'world': 'sphere-' + n.lower()}, f)
for n in compiled:
    c = n.lower()
    if not TEST:
        subprocess.run([sys.executable, '-I', os.path.join(HERE, 'tools', 'gen_harness.py'),
                        os.path.join(GLP, 'cascade', n, 'platform.vglp'), os.path.join(WORLDS, f'live_{c}'), n],
                       check=True, stdout=subprocess.DEVNULL)
    s = spec(os.path.join(WORLDS, f'live_{c}', 'platform.vglp'))
    s['id'], s['title'] = n, cat[n]['title']
    s['calendar'] = 'cal(alice, N)' in read(os.path.join(WORLDS, f'live_{c}', 'self.glp'))
    s.pop('raw_items', None)
    with open(os.path.join(WWW, 'specs', f'{c}.json'), 'w', encoding='utf-8') as f:
        json.dump(s, f)


# The Calculus (calculus/MIGRATION.md, the section Website, agreed by
# Website #2, 2026-11-15): until its owner adopts a contract, the Calculus's
# text of it is in CALCULUS_DIR, which until 2026-11-17 deploy/sweep.sh
# unpacked from the branch Calculus of GLP, now closed; after its adoption it
# is on main, and its printed artefacts in cascade/NAME/, as every contract is
# since 2026-11-16.  calculus/STATE.txt, where there is one, has a line for each
# contract: its name, its owner, and yes or no for certified by GLP's checker,
# compiled to GLP, and adopted by its owner.
# Since 2026-11-24 the Calculus keeps each contract in calculus/contracts/NAME/ (Code #37).
CALC = os.environ.get('CALCULUS_DIR') or next((d for d in (os.path.join(GLP, 'calculus', 'contracts'), os.path.join(GLP, 'calculus')) if os.path.exists(os.path.join(d, 'STATE.txt'))), os.path.join(GLP, 'calculus', 'contracts'))
calc_state = {}
if os.path.exists(os.path.join(CALC, 'STATE.txt')):
    for l in read(os.path.join(CALC, 'STATE.txt')).split('\n'):
        f = l.split()
        if len(f) == 5:
            calc_state[f[0]] = {'owner': f[1], 'certified': f[2] == 'yes', 'compiled': f[3] == 'yes', 'adopted': f[4] == 'yes'}


def calculus_of(n):
    """What the site shows of contract n from the Calculus: its state, and,
    until its owner adopts it, the text proposed; the full contract, from the
    branch until adoption and from cascade/n/ after it.  A contract is
    adopted when STATE.txt says so, or when its record of the cascade has
    its full contract, which its owner's adoption prints there; so a
    contract adopted on main shows its owner's full contract whatever the
    branch says, and still does when the branch is closed."""
    st = calc_state.get(n)
    own = os.path.join(GLP, 'cascade', n, 'full-contract.txt')
    if st is None and not os.path.exists(own):
        return None
    v = dict(st or {'owner': '', 'certified': True, 'compiled': True})
    v['adopted'] = bool(st and st['adopted']) or os.path.exists(own)
    if not v['adopted'] and os.path.exists(os.path.join(CALC, n, 'contract.txt')):
        v['proposed'] = read(os.path.join(CALC, n, 'contract.txt')).strip()
    # The Calculus's full contract, printed from the current texts, where it
    # has one: a record of the cascade keeps the full contract of the text it
    # was printed from, and 28 records were behind the Calculus on
    # 2026-11-24 (Calculus #11 to Website #6: the site shows the text of
    # calculus/contracts/NAME/ and its pragmas).
    calc_fc = os.path.join(CALC, n, 'full-contract.txt')
    fc = calc_fc if os.path.exists(calc_fc) else own if v['adopted'] else calc_fc
    return full_of(v, n, fc)


# A sphere's full contracts are printed by the Calculus's tools, as for the
# main site: calculus/tools/spheres.py --tree writes each sphere's texts into
# rev/, and the tree's tools/expand.py writes each full contract into exp/
# (Udi, 2026-12-21 14:04 UTC, in the project chat, through the coordinator:
# "yes", the Terse/Full button on both spheres).
FULLS, FULL_FAILS = '', set()
if ALONE or BASES:
    import tempfile
    import atexit
    _tree = tempfile.mkdtemp()
    atexit.register(shutil.rmtree, _tree, True)
    # The owners' texts are read from this repository at its commit, so a change
    # on main reaches the spheres when main is merged here, and not before.
    subprocess.run([sys.executable, '-I', os.path.join(GLP, 'calculus', 'tools', 'spheres.py'), '--tree', _tree, '--ref', 'HEAD'], check=True, stdout=subprocess.DEVNULL,
                   env={**os.environ, 'GLP_DIR': GLP})
    _s = os.path.join(_tree, OVER or 'abstract')
    os.makedirs(os.path.join(_s, 'sections'), exist_ok=True)
    # A contract expand.py names in a FAIL line has no full contract shown.
    _e = subprocess.run([sys.executable, '-I', os.path.join('tools', 'expand.py')], cwd=_s, capture_output=True, text=True)
    FULLS = os.path.join(_s, 'exp')
    FULL_FAILS = {re.split(r'(?::\d+)?: | cites ', l[len('FAIL: '):], maxsplit=1)[0] for l in (_e.stdout + _e.stderr).split('\n') if l.startswith('FAIL: ')}
    if FULL_FAILS:
        print('build.py: no full contract for %s; expand.py fails on it' % ', '.join(sorted(FULL_FAILS)))

# The implications of the contracts that a repository takes from a sphere, by
# the Calculus's tool (CSSN T24 and Villagers T6, 2026-12-30).  It takes two
# minutes on the digital sphere, so they are kept, by the commit's calculus/
# and the contracts' names, and only the last of each sphere.
SASX = ''
if VILLAGERS and OVER and BASES:
    import hashlib
    _names = sorted(cat[n]['name'] for n in BASES & KEEP)
    _kept = os.path.join(os.path.expanduser('~'), '.cache', 'grassroots-implications', OVER)
    SASX = os.path.join(_kept, hashlib.sha256('\n'.join([_git('rev-parse', 'HEAD:calculus').stdout] + _names).encode()).hexdigest()[:16])
    if not os.path.isdir(SASX):
        subprocess.run([sys.executable, '-I', os.path.join('tools', 'gcsas.py')] + _names, cwd=_s, check=True, stdout=subprocess.DEVNULL)
        shutil.rmtree(_kept, ignore_errors=True)
        shutil.copytree(os.path.join(_s, 'sasx'), SASX + '.new')
        os.rename(SASX + '.new', SASX)


def printed_schemas(n):
    """The implications of the text that a repository's site shows, as the
    repository prints them, contracts/n/full-schemas.txt, or, for a contract
    of the sphere that it inherits from, as the tool does (SASX)."""
    p = os.path.join(VILLAGERS, n, 'full-schemas.txt') if n in VILL else os.path.join(SASX, n + '.txt')
    return parse_calculus(read(p)) if os.path.exists(p) else ([], [])


def villagers_of(n):
    """A contract of the Villagers repository: its full contract, as its
    owner prints it, contracts/n/full-contract.txt, where there is one; a
    contract of a sphere, the one the Calculus's expand.py prints."""
    fc = os.path.join(FULLS, n + '.txt') if ALONE or n in BASES else os.path.join(VILLAGERS, n, 'full-contract.txt')
    if (ALONE or n in BASES) and cat.get(n, {}).get('name') in FULL_FAILS:
        return None
    if not os.path.exists(fc):
        return None
    return full_of({'owner': cat[n]['owner'] if n in BASES else SUB, 'certified': False, 'compiled': False, 'adopted': True}, n, fc)


def full_of(v, n, fc):
    """v with the full contract fc, where it exists, copied into the site."""
    if os.path.exists(fc):
        os.makedirs(os.path.join(WWW, 'stack', n), exist_ok=True)
        shutil.copy(fc, os.path.join(WWW, 'stack', n, 'full-contract.txt'))
        v['full'] = f'stack/{n}/full-contract.txt'
        # The full contract in the form of the contract itself, for the page
        # to show the two in one box (Udi, 2026-11-16, to Website #2): its
        # lines before the clauses, and each clause with the contract and
        # number it is from, 'GKK:1'; a line that opens with % is the tools'.
        pre, cls = [], []
        for l in [l for l in read(fc).split('\n') if l.strip() and not l.startswith('%')][1:]:
            # A clause may be labelled with several, 'Booking:1, Tennis
            # Courts:1.' (Udi, 2026-11-19, to Website #4: the Booking clauses
            # were missing from Tennis Courts' full contract).
            m = re.match(r"([A-Z][A-Za-z' -]*?:\d+(?:, [A-Z][A-Za-z' -]*?:\d+)*)\. (\S) (.+?)([.:])\s+(.*)$", l)
            if m:
                cls.append({'n': m.group(1), 'mod': m.group(2), 'name': m.group(3), 'sep': m.group(4), 'text': m.group(5)})
            elif not cls:
                pre.append(l.strip())
        v['fullc'] = {'preamble': '\n'.join(pre), 'clauses': cls}
    return v


about = json.loads(read(os.path.join(HERE, 'web', 'about.json')))
look = json.loads(read(os.path.join(GLP, 'programs', 'apps', 'look.json')))
# The papers' PDFs: those tools/papers_sync.py keeps current in PAPERS_DIR on
# the server, with its state.json; a build with no PAPERS_DIR links none.
synced = os.environ.get('PAPERS_DIR') or ''
pdfs = {}
if synced and os.path.isdir(synced):
    for f in os.listdir(synced):
        if f.endswith('.pdf') and f[:-4] not in BRANCH_ONLY:
            pdfs[f] = os.path.join(synced, f)
served = {f[:-4] for f in pdfs}
paper_state = load_state(synced) if synced else {}
byid = dict(cat)


def ancestors(cid):
    out = []
    for p in byid[cid]['extends']: out += [p] + ancestors(p)
    return out


shown = set(cat) & KEEP


def nearest(cid):
    out = []
    for p in byid[cid]['extends']:
        out += [p] if p in shown else nearest(p)
    return list(dict.fromkeys(out))


def look_line(pragmas):
    """The look a contract's interface pragmas open with, 'Look: <icon>,
    <family>' (GSC's Section 2, 34bc713), as (icon, family); None where the
    first line is not it."""
    for l in pragmas:
        if l.strip() in ('Interface pragmas', 'Implementation pragmas'):
            continue
        m = re.match(r'Look:\s*(.+?),\s*([\w-]+)\s*$', l.strip())
        return (m.group(1), m.group(2)) if m else None
    return None


# The contracts of a repository's site whose record of the cascade is of an older text.
OLDER = set()
contracts = []
for n in sorted((set(compiled) | set(cat)) & KEEP):
    c = dict(cat[n])
    d = os.path.join(GLP, 'cascade', n) if not ALONE else os.path.join(BUILD, 'no-record')
    # The icon and family the contract's Look line names, where its owner
    # wrote one, and else about.json's, which holds them until then.
    # A Digital X has X's, as the main site's contract X has them.
    _a = about.get(n) or about.get(c.get('textOf', '')) or about.get(n.removeprefix('Digital-')) or ['📄', 'other', '']
    _icon, _family = look_line(c.get('pragmas', [])) or (_a[0], _a[1])
    c['icon'], c['family'], c['about'] = _icon, _family, _a[2] or c['title'] + '.'
    # The shown name starts with the letters, and a contract built on another
    # names the base by its letters, never by its full title: "GDO-L: GDO with
    # Labels" (Udi, 2026-11-07).  The base is named by its shown name, so a
    # contract named in words, Backed Community Bank, keeps its name whole
    # (Website #6, 2026-11-24).
    t = c['title']
    for p in c['extends']:
        if p in cat:
            t = re.sub(re.escape(cat[p]['title']), cat[p]['name'], t, flags=re.I)
    c['label'] = f"{c['name']}: {t}" if t != c['name'] else c['name'] 
    c['cascade'] = n in compiled
    c['dir'] = os.path.relpath(os.path.dirname(MAIN_TEXTS.get(n, texts[n])), GLP) if n in texts and n not in VILL else ''
    _own = next((l for l in c['meta'] if l.startswith('% Owner:')), '')
    if not ALONE and n not in VILL and key_of(_own) is None and 'No paper' not in _own and PAPER_AT.get(n):
        _own = f"% Owner: {c['owner'] or 'none'} ({PAPER_AT[n]})"
    c['paper'] = cite_of(SUBSITES[SUB].get('paper', SUB), served, paper_state) if n in VILL else paper_of(_own, served, paper_state)
    c['paperKey'] = key_of(_own)
    c['schemaHeader'], c['schemas'] = parse_schemas(os.path.join(d, 'schemas.txt'))
    # On a repository's site the record of the cascade may be of an older text:
    # the page shows the implications of the text it shows, and a verdict and a
    # platform only where the record has the same (docs/decisions.md; CSSN T24,
    # 2026-12-30: Children had 43 implications there, of its 57).
    if n in VILL or VILLAGERS and n in BASES:
        acts = lambda ss: [(x['name'], x.get('adds'), x.get('removes'), x.get('needs'), x.get('guarded')) for x in ss]
        was, (c['schemaHeader'], c['schemas']) = c['schemas'], printed_schemas(n)
        if acts(was) != acts(c['schemas']):
            d = os.path.join(BUILD, 'no-record')
            OLDER.add(n)
    c['verdict'] = read(os.path.join(d, 'verdict.txt')).strip() if os.path.exists(os.path.join(d, 'verdict.txt')) else ''
    # The app is compiled from the record, so a page with a newer text offers none.
    c['live'], c['noteBefore'], c['layers'] = n in compiled and n not in OLDER or n in sphere_apps, '', {}
    # Whether the record has a platform, whatever runs: on a test site built
    # over a tree with no world nothing is live, and the
    # table still counts the platforms printed and compiled.
    c['platform'] = has_platform(n) and not d.endswith('no-record') or SUB == 'Digital' and n in sphere_apps
    # Why a contract with a record has no app: the compiler's reasons, as
    # cascade.sh writes them into platform.vglp in place of a platform; a
    # contract with no record has not been through the cascade.
    c['record'] = os.path.isdir(d)
    # A parametric contract has no realisation, so no platform, by design
    # (GSC, Definition Parametric contract); its manifest says so on its
    # 'Parametric:' line (GCE's audit proposal, Grassroots-Audit PR 28).
    mf = os.path.join(d, 'manifest.md')
    c['parametric'] = os.path.exists(mf) and any(l.startswith('- Parametric:') for l in read(mf).split('\n'))
    pv = os.path.join(d, 'platform.vglp')
    # Asked only of a record that has no platform: on a test site with no
    # world nothing is live, and a whole platform read as its reasons made
    # /next's data.js 8 MB (2026-11-16).
    c['notCompiled'] = [] if c['live'] or c['platform'] or not os.path.exists(pv) else not_compiled(read(pv))
    if n in sphere_verdict:
        c['verdict'] = sphere_verdict[n]
    if n in sphere_refused:
        c['notCompiled'] = sphere_refused[n]
    if SUB == 'Abstract' and n in sphere_apps:
        c['appOf'] = 'Digital-' + n
    if SUB == 'Digital' and n in sphere_apps:
        # The program of the app, as the compiler prints it, whole: its tables and the agent and the app that every contract has.
        os.makedirs(os.path.join(WWW, 'stack', n), exist_ok=True)
        t = read(os.path.join(sphere_apps[n], 'self.glp'))
        with open(os.path.join(WWW, 'stack', n, 'platform.glp'), 'w', encoding='utf-8') as f:
            f.write(t)
        c['layers']['glp'] = {'file': f'stack/{n}/platform.glp', 'lines': t.count('\n')}
    for k, f in LAYERS:
        if os.path.exists(os.path.join(d, f)):
            os.makedirs(os.path.join(WWW, 'stack', n), exist_ok=True)
            shutil.copy(os.path.join(d, f), os.path.join(WWW, 'stack', n, f))
            c['layers'][k] = {'file': f'stack/{n}/{f}', 'lines': read(os.path.join(d, f)).count('\n')}
    # The Full contract button's text (Udi, 2026-11-15, to Calculus #6,
    # verbatim: "i want the web to include for each contract a button you
    # press 'full contract' that show the full contract"), and the Calculus's
    # proposed text and state.
    c['calculus'] = villagers_of(n) if n in VILL or n in BASES else calculus_of(n)
    # A contract that builds on one with no platform is drawn building on the nearest shown ones.
    ps = nearest(n)
    c['extends'] = [p for p in ps if not any(p in set(ancestors(q)) for q in ps if q != p)]
    c.pop('meta')
    contracts.append(c)

for c in contracts:
    for s in c['schemas']:
        # The Calculus's form names each act's origin itself.
        # An act a later clause changes, 'Booking:1+Tennis Courts:1', is from
        # the contract it was first written in, and is this contract's own
        # where this contract's clause is among its labels.
        if s.get('origin'):
            by = s.pop('by', [])
            s['from'] = c['id'] if c['id'] in by else s.pop('origin')
            s.pop('origin', None)
            continue
        s['from'] = c['id']
        for a in ancestors(c['id']):
            if a in shown and any(x['name'] == s['name'] for x in next(k for k in contracts if k['id'] == a)['schemas']):
                s['from'] = a

# The relations each contract states, checked against the schemas (GSC,
# Section 8), and each app of programs/apps as a certified artefact, both
# through the REPL and cached (tools/certify.py); CERTIFY=0 skips both, for a
# quick build of the pages alone.
if os.environ.get('CERTIFY', '1') != '0':
    # The relations are not checked for now (Udi, 2026-11-16, to Website #2):
    # certify.relations checks them by GSC's definitions, 'an extension
    # deletes nothing', and the Calculus, the authority on the relations since
    # 2026-11-15, defines them otherwise, so its verdicts would mislead (28 of
    # 102 'disagree' on the adopted contracts).  RELATIONS_CHECK=1 runs it,
    # for when it follows the Calculus's definitions.
    checks = certify.relations([{'id': c['id'], 'path': texts[c['id']], 'rels': c.get('rels', {}), 'rels_of': c.get('rels_of', [])} for c in contracts]) if os.environ.get('RELATIONS_CHECK') == '1' else {}
    arts = certify.artefacts(os.path.join(WWW, 'artefacts'))
else:
    checks, arts = {}, {}
def relations_of(n):
    """The Calculus's verdict on each relation contract n's first line states,
    as calculus/tools print it into its record, cascade/n/relations.txt, one
    line a relation: 'GSN extends GSG: holds', or 'CnC restricts it (GCoop
    and TC): FAILS: <act>: <what>; ...' (Calculus #6, 2026-11-16 07:23 UTC).
    The site prints each line and says nothing of its own; a record with no
    such file has no verdict."""
    f = os.path.join(GLP, 'cascade', n, 'relations.txt')
    out = []
    # A sphere's contract has no record of its own revision yet, and the
    # cascade's record of the contract of the same name is of an older text
    # (audit 334).
    if ALONE or BASES and n in OLDER:
        return out
    for l in read(f).split('\n') if os.path.exists(f) else []:
        m = re.match(r'(.+?): (holds|FAILS)(?::\s*(.*))?$', l.strip())
        if m and not l.startswith('%'):
            out.append({'line': m.group(1), 'result': 'agrees' if m.group(2) == 'holds' else 'disagrees', 'why': m.group(3) or ''})
    return out


NOT_CHECKED = "no record of this revision of the sphere yet" if ALONE else "the site's check does not yet follow the Calculus's definitions of the relations"
for c in contracts:
    c['checks'] = relations_of(c['id']) or checks.get(c['id']) or (
        [{'base': b, 'rel': r, 'result': 'open', 'why': NOT_CHECKED} for b, rs in (c.get('rels_all') or {k: [v] for k, v in (c.get('rels') or {}).items()}).items() for r in rs]
        + [{'base': x['base'], 'rel': x['rel'], 'of': x['of'], 'result': 'open', 'why': NOT_CHECKED} for x in c.get('rels_of', [])])
    a = arts.get(c['id'].lower().replace('-', '_'))
    c['artefact'] = ({'file': 'artefacts/' + a['file'], 'key': a['key']} if a and 'file' in a else {'why': a['why']} if a else None)
# No relation of a sphere's contract is shown as holding until a record of the
# sphere's own revision says so (audit 334).
if ALONE and any(r['result'] != 'open' for c in contracts for r in c['checks']):
    raise SystemExit('build.py: a contract of the sphere %s shows a verdict on a relation with no record of its revision' % SUB)
with open(os.path.join(WWW, 'relations.json'), 'w', encoding='utf-8') as f:
    json.dump({c['id']: c['checks'] for c in contracts if c['checks']}, f, ensure_ascii=False, indent=1)

# A contract the Calculus has and its owner has not written, SGSG today: listed
# from the Calculus with its proposed text and nothing in force, until its
# owner adopts it (calculus/MIGRATION.md, Website, item 2).
# A contract of the Calculus with no owner ('none' in calculus/contracts/STATE.txt),
# the Villagers repository's thirteen today, is not on the main globe: the
# Villagers contracts stay on the Villagers site (Udi, 2026-11-26 16:48 UTC:
# "villagers-specific contracts stay there and not imported back to the main
# globe").
calc_only = [n for n in sorted(set(calc_state) - set(cat) if not VILLAGERS else []) if calc_state[n]['owner'] != 'none' and 'proposed' in (calculus_of(n) or {})]
for n in calc_only:
    v = calculus_of(n)
    if not v or 'proposed' not in v:
        continue
    lines = v['proposed'].split('\n')
    title = lines[0].split(': ', 1)[1] if ': ' in lines[0] else n
    # The first line names what it builds on: 'X extends Y.' before
    # 2026-11-26, 'X inherits from Y, Z and W.' since the Calculus's first
    # lines (c63b27e), X its title; each name, as the title lines spell it
    # ('Lost and Found'), found longest first, a contract of the Calculus
    # alone that it builds on being one of them too.
    m = next((re.match(re.escape(t) + r' (?:extends|inherits from) ([^.]+)\.', l) for l in lines for t in (title, n, lines[0].strip()) if l.startswith((t + ' extends ', t + ' inherits from '))), None)
    known = {**{k: v for k, v in NAMEID.items() if v in cat}, **{x.replace('-', ' '): x for x in calc_only}}
    ext, rest = [], m.group(1) if m else ''
    for k in sorted(known, key=len, reverse=True):
        if re.search(r'\b' + re.escape(k) + r'\b', rest):
            rest = re.sub(r'\b' + re.escape(k) + r'\b', ' ', rest)
            ext.append(known[k])
    _a = about.get(n, ['📄', 'other', ''])
    contracts.append({'id': n, 'title': title, 'label': f'{n}: {title}', 'preamble': '', 'clauses': [], 'pragmas': [],
                      'extends': ext, 'rels': {x: 'extends' for x in ext}, 'relation': 'extends', 'owner': '' if v['owner'] == 'none' else v['owner'],
                      'source': 'calculus', 'icon': _a[0], 'family': _a[1], 'about': _a[2] or title + '.',
                      'cascade': False, 'dir': '', 'paper': {}, 'schemaHeader': [], 'schemas': [], 'verdict': '',
                      'live': False, 'noteBefore': '', 'layers': {}, 'record': False, 'notCompiled': [],
                      'checks': [], 'artefact': None, 'calculus': v})
commit = subprocess.run(['git', '-C', GLP, 'log', '-1', '--format=%H %cs'], capture_output=True, text=True).stdout.split()
for f in os.listdir(os.path.join(HERE, 'web')):
    if f.endswith(('.html', '.js', '.png', '.ico', '.jpg', '.svg')):
        shutil.copy(os.path.join(HERE, 'web', f), os.path.join(WWW, f))
# The page an invitation link opens, peoplesweb.org/i (GNA, Section 6,
# Invitation links), and the file that names the Grassroots App to iOS as the
# app that opens such a link.
for d in ('i', '.well-known', 'katex', 'inter', 'lang'):
    shutil.copytree(os.path.join(HERE, 'web', d), os.path.join(WWW, d), dirs_exist_ok=True)
# The Villagers site's link preview says what it is (Udi, 2026-11-25: "link
# preview of villagers should reflect what it is"): its title, line, address
# and picture, web/og-villagers.jpg (tools/og.js, OG_URL, OG_TITLE, OG_LINE).
for f in os.listdir(WWW):
    if re.fullmatch(r'og-[a-z]+\.jpg', f):
        if VILLAGERS and f == f"og-{SUBSITES[SUB]['path']}.jpg":
            shutil.copy(os.path.join(WWW, f), os.path.join(WWW, 'og.jpg'))
        os.remove(os.path.join(WWW, f))
# The languages with a translation, web/lang/<code>.json (web/nav.js, DONE).
t = read(os.path.join(WWW, 'nav.js'))
if 'const DONE = [];' not in t:
    raise SystemExit('nav.js has no const DONE = [];')
with open(os.path.join(WWW, 'nav.js'), 'w', encoding='utf-8') as f:
    f.write(t.replace('const DONE = [];', 'const DONE = ' + json.dumps(sorted(x[:-5] for x in os.listdir(os.path.join(HERE, 'web', 'lang')) if re.fullmatch(r'[a-z]{2}\.json', x))) + ';'))
# The heading above the contracts is the sphere's name, SPHERE.
t = read(os.path.join(WWW, 'index.html'))
if '<h2 id="sphere">Grassroots Sphere</h2>' not in t:
    raise SystemExit('index.html has no <h2 id="sphere">Grassroots Sphere</h2>')
with open(os.path.join(WWW, 'index.html'), 'w', encoding='utf-8') as f:
    f.write(t.replace('<h2 id="sphere">Grassroots Sphere</h2>', f'<h2 id="sphere">{SPHERE}</h2>'))
# The home of the spheres (spheres_home) keeps the site's name, The Grassroots Sphere, its address and its picture; the heading over its globe names the sphere that it shows (Website T12, 2026-12-31).
LISTS = os.environ.get('SITE_LISTS') == '1'
if VILLAGERS and not LISTS:
    LINE, PATH = SUBSITES[SUB]['line'], SUBSITES[SUB]['path']
    t = read(os.path.join(WWW, 'index.html'))
    for old, new in [('<meta name="description" content="Social contracts that run: apps owned and run by the people who use them, on their own phones.">', f'<meta name="description" content="{LINE}">'),
                     ('<meta property="og:title" content="The Grassroots Sphere">', f'<meta property="og:title" content="{SPHERE}">'),
                     ('<meta property="og:description" content="Social contracts that run: apps owned and run by the people who use them, on their own phones.">', f'<meta property="og:description" content="{LINE}">'),
                     ('<meta property="og:url" content="https://peoplesweb.org/">', f'<meta property="og:url" content="https://peoplesweb.org/{PATH}/">'),
                     ('<meta property="og:image" content="https://peoplesweb.org/og.jpg">', f'<meta property="og:image" content="https://peoplesweb.org/{PATH}/og.jpg">'),
                     ('<meta property="og:image:alt" content="The grassroots contracts on a sphere, beside the name of the Grassroots Sphere">', '<meta property="og:image:alt" content="' + SUBSITES[SUB]['alt'].replace('{SOUTH}', SOUTH) + '">'),
                     ('<title>The Grassroots Sphere</title>', f'<title>{SPHERE}</title>')]:
        if old not in t:
            raise SystemExit(SUB.lower() + ': index.html has no ' + old)
        t = t.replace(old, new)
    with open(os.path.join(WWW, 'index.html'), 'w', encoding='utf-8') as f:
        f.write(t)
    # The site's sphere names the bar (web/nav.js, OWN).
    t = read(os.path.join(WWW, 'nav.js'))
    if "const OWN = ''," not in t:
        raise SystemExit("nav.js has no const OWN = '',")
    with open(os.path.join(WWW, 'nav.js'), 'w', encoding='utf-8') as f:
        f.write(t.replace("const OWN = '',", 'const OWN = ' + json.dumps(SPHERE) + ','))
    # The site's sphere names each page's title and its site name.
    NAME = SPHERE
    if NAME:
        for f in os.listdir(WWW):
            if f.endswith('.html'):
                t = read(os.path.join(WWW, f))
                t = re.sub(r'<title>([^<]* · )?The Grassroots Sphere</title>', lambda m: '<title>' + (m.group(1) or '') + NAME + '</title>', t)
                t = t.replace('<meta property="og:site_name" content="The Grassroots Sphere">', f'<meta property="og:site_name" content="{NAME}">')
                t = re.sub(r'(<meta property="og:title" content="[^"]*?)The Grassroots Sphere"', lambda m: m.group(1) + NAME + '"', t)
                with open(os.path.join(WWW, f), 'w', encoding='utf-8') as g:
                    g.write(t)
if served:
    os.makedirs(os.path.join(WWW, 'papers'), exist_ok=True)
    for f, path in pdfs.items():
        shutil.copy(path, os.path.join(WWW, 'papers', f))
    # Which papers failed to build, so that a check from outside the server sees a PDF older than its source; the error itself, lines of a private source, stays on the server.
    with open(os.path.join(WWW, 'papers', 'state.json'), 'w', encoding='utf-8') as f:
        json.dump({k: {'changed': s.get('changed', '')[:10], **({'failing': s.get('failing', 'yes')} if s.get('error') else {})} for k, s in sorted(paper_state.items())}, f, indent=1)
# The projects (tools/directories.py): each with its papers, each paper with
# its citation, its contracts and its directories, and under Code the
# directories with no paper, a tree in which each is once (Udi, 2026-11-12, to
# GSA #5); the Papers page lists the same projects' papers, and after them the
# papers no project holds.  What no entry covers, and what does not fit the
# tree, the build prints and the page shows, so that every directory is
# accounted for.
PKEY = SUBSITES[SUB].get('paper', SUB) if SUB else ''
# A sphere's contracts are the Calculus's, whose directory calculus/ is (tools/directories.py), and its paper has no
# entry on the site, private until Udi says (directories.py, PROJECTS).
projects, code, faults = ([{'id': 'Calculus', 'name': next((n for i, n, _ in directories.PROJECTS if i == 'Calculus'), 'Calculus'), 'dirs': ['calculus/' + SUBSITES[SUB]['path']], 'papers': []}], [], []) if ALONE else ([{'id': SUB, 'name': (cite_of(PKEY, served, paper_state) or {}).get('title', SUB), 'dirs': [],
                             'papers': [{'key': PKEY, 'dirs': [], 'contracts': [{'id': c['id'], 'items': []} for c in contracts if c['id'] in VILL]}]}], [], []) if VILLAGERS else directories.tree(GLP, [(c['id'], os.path.relpath(texts[c['id']], GLP), c.pop('paperKey')) for c in contracts if c['id'] in texts])
# The home of the test site, the abstract sphere, has the lists of the whole site, every paper and every project
# (spheres_home): a contract is its paper's whose owner has the contract of its name on main, else the Calculus's.
if LISTS:
    projects, code, faults = directories.tree(GLP, [(c['id'], os.path.relpath(texts[c['id']], GLP), key_of(next((l for l in read(MAIN_TEXTS[c['id']]).split('\n') if l.startswith('% Owner:')), '')) if c['id'] in MAIN_TEXTS else None) for c in contracts])
    for x in [q for p in projects for q in p['papers'] + p['dirs']] + code:
        for c in x.get('contracts', []):
            c['items'] = [i for i in c['items'] if i['k'] in ('directory', 'text')]
for p in projects:
    for q in p['papers']:
        q['cite'] = cite_of(q['key'], served, paper_state) or {}
        if not q['cite']:
            faults.append(f"the paper {q['key']} of {p['id']} is not in tools/papers.py")
lost = [] if VILLAGERS else directories.unaccounted(GLP)
if lost:
    print('directories: no entry answers for ' + ', '.join(lost))
for f in faults:
    print('projects: ' + f)
# What a contract's page shows only when asked, its speech-act schemas, its
# pragmas (Udi, 2026-12-04) and its full contract, is a file of its own, detail/<NAME>.json, which the page
# fetches then; data.js, which every page loads, keeps their counts.  With
# them in it data.js was 3.2 MB after the Calculus migration, the full schemas
# of GO's family being some ninety a contract, and the home page was slow
# (Udi, 2026-11-16, to Website #2).
os.makedirs(os.path.join(WWW, 'detail'), exist_ok=True)
for c in contracts:
    sch = c.pop('schemas')
    c.pop('schemaHeader', None)
    prag = '\n'.join(c.pop('logic', []) + c.pop('pragmas', []))
    c['pragmas'] = bool(prag)
    k = c.get('calculus') or {}
    with open(os.path.join(WWW, 'detail', c['id'] + '.json'), 'w', encoding='utf-8') as f:
        json.dump({'schemas': sch, 'fullc': k.pop('fullc', None), 'pragmas': prag}, f, ensure_ascii=False)
    if c.get('calculus') is not None:
        c['calculus']['hasFull'] = os.path.exists(os.path.join(WWW, 'stack', c['id'], 'full-contract.txt'))
    c['acts'] = [len(sch), sum(1 for s in sch if s.get('from') == c['id'])]
with open(os.path.join(WWW, 'data.js'), 'w', encoding='utf-8') as f:
    data = {'contracts': contracts, 'families': look['families'], 'glpCommit': commit, 'projects': projects, 'code': code,
            'noPaper': [] if VILLAGERS and not LISTS else [{'id': i, 'name': n, 'repo': r} for i, n, r in directories.NO_PAPER],
            'otherPapers': [] if VILLAGERS and not LISTS else foundational(served, paper_state, but={k for _, _, ks in directories.PROJECTS for k in ks}),
            'unaccounted': lost, 'faults': faults, 'operations': OPERATIONS}
    if TEST:
        # The test site's pages are one level below the site's root, and the
        # API they call is the live server's, at the root.
        data['test'], data['api'] = True, ''
    if VILLAGERS:
        # The globe upside down: the contract built on all the others at the
        # south pole (web/index.html, D.flip).
        data['south'], data['site'] = ('' if ALONE else SOUTH), SUBSITES[SUB]['path']
        data['villagersCommit'] = subprocess.run(['git', '-C', os.path.dirname(VILLAGERS.rstrip('/')), 'log', '-1', '--format=%H %cs'], capture_output=True, text=True).stdout.split()
    if os.environ.get('LITTLE_SPHERES'):
        # The little spheres of the home page (web/index.html), and the one that this is.
        data['spheres'], data['here'] = json.loads(os.environ['LITTLE_SPHERES']), SUBSITES[SUB]['path']
    if LISTS:
        data['moved'] = moved()
    f.write('window.DATA = ' + json.dumps(data, ensure_ascii=False) + ';\n')
# How it works has the button of the friendship app and the words on the live apps and the records only where the site has them.
_how, _live = os.path.join(WWW, 'how.html'), {c['id'] for c in contracts if c['live']}
_app = next((n for n in ('Digital-Friendship', 'Friendship') if n in _live), '')
t = read(_how)
if 'href="app.html?c=friendship"' not in t or '<section id="try">' not in t or '<p class="small" id="seven">' not in t:
    raise SystemExit('how.html has no button of the friendship app, no section try or no line seven')
if _app:
    t = t.replace('href="app.html?c=friendship"', f'href="app.html?c={_app.lower()}"')
else:
    t = re.sub(r'  <!-- 5 -->\n  <section id="try">.*?</section>\n', '', t, flags=re.S)
if not any(c['platform'] for c in contracts):
    t = re.sub(r'    <p class="small" id="seven">.*?</p>\n', '', t)
with open(_how, 'w', encoding='utf-8') as f:
    f.write(t)
# Each page names data.js and nav.js by their content, data.js?v=<hash>, so that a page never runs with a copy of an earlier build that the browser kept.
_v = {}
for f in ('data.js', 'nav.js'):
    with open(os.path.join(WWW, f), 'rb') as g:
        _v[f] = hashlib.sha256(g.read()).hexdigest()[:12]
for f in os.listdir(WWW):
    if f.endswith('.html'):
        t = read(os.path.join(WWW, f))
        for s, h in _v.items():
            t = t.replace(f'<script src="{s}">', f'<script src="{s}?v={h}">')
        with open(os.path.join(WWW, f), 'w', encoding='utf-8') as g:
            g.write(t)
print(len(contracts), 'contracts:', ' '.join(c['id'] for c in contracts))
