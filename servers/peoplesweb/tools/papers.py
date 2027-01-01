"""Each contract's paper, as the site's balloons cite it: the full citation --- title and authors --- and an arXiv link where the paper is on arXiv, else a PDF the site serves, with its state.

This file is the one record of the site's papers, each paper's repository, main file, title, authors and arXiv identifier (Coordination, 2026-11-11).  Which paper a contract belongs to is read from the contract itself, the % Owner line of its NAME.txt, which names the paper's main file under /Grassroots/<DIR>/; this file cites each paper.  The arXiv identifiers, titles and authors of the published papers are Bib-Grassroots' entries; the others' are their main files'.  The PDFs are built by the sweep from the paper repositories (tools/papers_sync.py) and served as last built.
"""
import json
import os
import re

BY_DIR = {
    'GSC': {'title': 'From Grassroots Contract to Grassroots App',
            'authors': 'James Golike, Andy Lewis-Pye, Ehud Shapiro and Nimrod Talmon', 'arxiv': '2609.06231'},
    'GC': {'title': 'Grassroots Currencies: Turning Mutual Trust into Liquidity',
           'authors': 'Ehud Shapiro', 'arxiv': '2202.05619'},
    'GB': {'title': 'Grassroots Bonds: Financing by the People, for the People',
           'authors': 'Ehud Shapiro', 'arxiv': '2603.13671'},
    'SGC': {'title': 'Sovereign Grassroots Currencies: A CBDC Architecture for Credit and Monetary Policy',
            'authors': 'Ehud Shapiro', 'arxiv': '2609.27727'},
    'GCC': {'title': 'Grassroots Community Currencies', 'authors': 'Anonymous', 'pdf': 'GCC'},
    'GAI': {'title': 'Corralling AI Risks with Grassroots Contracts', 'authors': 'Ehud Shapiro',
            'pdf': 'GAI', 'state': 'uploaded to arXiv, number pending'},
    'CSSN': {'title': 'Child-Safe Social Networking: From Grassroots Contract to App', 'authors': 'Anonymous', 'pdf': 'CSSN'},
    'SRC': {'title': 'Trust, Distrust and Committed Dynamics for Sybil-Resilient Communities in Social Graphs',
            'authors': '', 'pdf': 'SRC'},
    'GRH': {'title': 'Grassroots Ride-Hailing', 'authors': 'Anonymous', 'pdf': 'GRH'},
    'GFF': {'title': 'Grassroots Feeds and Followers', 'authors': 'Anonymous', 'pdf': 'GFF'},
    'GSA': {'title': 'The Grassroots Super-App and App Store', 'authors': 'Anonymous',
            'pdf': 'GSA', 'state': 'uploaded to arXiv, number not yet announced'},
    'GNA': {'title': 'GLP Networking API and Services', 'authors': 'Dan Bachar and Ehud Shapiro', 'pdf': 'GNA'},
    # GO's contracts (programs/go) cite it, in preparation; title and authors
    # as its main file has them, Bib-Grassroots having no entry (Code #27,
    # 2026-11-11, from GO 84c9335).
    'GO': {'title': 'Grassroots Organisations: Building Digital Banks, Networks, Corporations and Cooperatives',
           'authors': 'Anonymous', 'pdf': 'GO'},
    # GM's contracts (programs/gm), in preparation, no PDF served yet;
    # its main file is anonymous (\documentclass[...,anonymous,...]; Udi, 2026-11-25).
    'GM': {'title': 'Anonymous Grassroots Matching: Dating, Exchanging, Booking', 'authors': 'Anonymous'},
    # The one paper of the Villagers site, peoplesweb.org/villagers
    # (deploy/villagers.sh; Udi, 2026-11-25); title and author as its main file has them.
    'Villagers': {'title': 'Villagers: A Grassroots Contract for Village Digital Life', 'authors': 'Anonymous', 'pdf': 'Villagers'},
    # LWG, Nimrod Talmon's project and paper, in preparation, no PDF served
    # yet (Udi, 2026-11-19: Nimrod owns a paper as Udi does).
    'LWG': {'title': 'From Laws and Whitepapers to GrassApps', 'authors': 'Nimrod Talmon'},
    # The one paper of the Children site, peoplesweb.org/children (deploy/subsite.sh
    # Children; Udi, 2026-11-29), written by the CSSN Cowork session; its title is
    # its main file's, which tools/papers_sync.py records, this one standing until then.
    'Children': {'title': 'Children: Grassroots Contracts for Child Rights by Design', 'authors': 'Anonymous', 'pdf': 'Children'},
    # The UI structures and styles of the apps (programs/gce/ui), GUI's, in
    # preparation; title and author as its
    # main file has them.  No source in SOURCES yet: its Overleaf project has
    # no GitHub copy, so the site lists it with no PDF.
    'GUI': {'title': 'The Grassroots UI Layer', 'authors': 'Nimrod Talmon', 'pdf': 'GUI'},
}

# Where each paper's source is, this file being the one record of it: its repository under EShapiro2 on GitHub, the one Overleaf syncs with, and its main file.  tools/papers_sync.py builds each from there; a paper on arXiv gets a PDF too, served as Updated while its repository is ahead of its latest arXiv version.
SOURCES = {
    'GSC': {'repo': 'Jurix-Formal-Grassroots-Social-Contracts', 'main': 'main.tex'},
    'GC': {'repo': 'GC-Grassroots-Currencies', 'main': 'main_Grassroots_Currencies.tex'},
    'GB': {'repo': 'Grassroots-Bonds', 'main': 'main_Grassroots_Bonds.tex'},
    'SGC': {'repo': 'SGC-Sovereign-Grassroots-Currencies', 'main': 'main_SGC.tex'},
    'GCC': {'repo': 'GCC-Grassroots-Commmunity-Currencies', 'main': 'main_SGC.tex'},
    'GAI': {'repo': 'GAI-Grassroots-Building-AI-Resilience-with-AI', 'main': 'main_characterisation_ArXiv.tex'},
    'CSSN': {'repo': 'SGLP', 'main': 'main_CSSN.tex'},
    'SRC': {'repo': 'SRC---Sybil-Resilient-Communities', 'main': 'main-distrust-layers.tex'},
    'GRH': {'repo': 'GRH-Grassroots-Ride-Hailing', 'main': 'main_GRH.tex'},
    'GFF': {'repo': 'GFF-Grassroots-Feeds-and-Followers', 'main': 'main_CSSN.tex'},
    'GSA': {'repo': 'GSG-Grassroots-Social-Graph', 'main': 'main_SGSG.tex'},
    'GNA': {'repo': 'GLP-Networking-API', 'main': 'main.tex'},
    'GO': {'repo': 'GO-Grassroots-Organisations', 'main': 'main_characterisation_ArXiv.tex'},
}
# The commit that a paper's PDF is built from while Udi reviews its revision in Overleaf, which has the main branch (Udi, 2026-12-31 15:16 UTC).  Delete the entry to follow the main branch again.
HOLD = {'CSSN': '47caa759b593f6a8b98c5b7c805330fd61ccaf2c'}
# Papers built only when asked by name (tools/papers_sync.py, PAPERS_ONLY), not by the hourly sweep of the live site's papers: the Villagers paper, which deploy/villagers.sh builds for peoplesweb.org/villagers.
ONLY_SOURCES = {'Villagers': {'repo': 'Villagers', 'main': 'main.tex'}, 'Children': {'repo': 'Children', 'main': 'main.tex'}}
# Built from a copy with these replacements, the repository left as it is:
# acmart wants a country in every affiliation, which Overleaf forgives
# (Udi, 2026-11-07: not to be fixed in GFF's repository).
FIXES = {'GFF': [(r'\affiliation{}', r'\affiliation{\country{}}')]}
# The foundational papers' sources (FOUNDATIONAL below), each by its project's directory, repository and main file; built and compared with arXiv as the contracts' papers are, so each is linked as Updated beside arXiv while its repository is ahead (Udi, 2026-11-10).
SOURCES.update({
    'GLP-Spec': {'repo': 'GLP-ICLP-2026', 'main': 'main-GLP-ICLP-2026.tex'},
    'TGLP': {'repo': 'Moded-Types', 'main': 'main_tglp.tex'},
    'IGLP': {'repo': 'CGLP', 'main': 'main_iglp.tex'},
    'VMAT': {'repo': 'Grassroots-atomic-transactions', 'main': 'main VMAT.tex'},
    'vGLP': {'repo': 'VEUI-Volition-Elicitation-Rationalizing-the-GLP-Smartphone-User-Interface', 'main': 'main_UIVE.tex'},
    'sGLP': {'repo': 'svGLP-Stochastic-Volitional-GLP', 'main': 'main_svGLP.tex'},
    'CGP': {'repo': 'Global-Platforms-Characterization-ArXiv-2025', 'main': 'main_characterisation_ArXiv.tex'},
    'GPAT': {'repo': 'ICDCN-2026', 'main': 'main_GPAT.tex'},
    'SPM': {'repo': 'SPM-Securing-People-and-their-Machines', 'main': 'main SPM.tex'},
    'DSA': {'repo': 'DSA', 'main': 'main.tex'},
    'Federation': {'repo': 'Grassroots-Federation', 'main': 'main.tex'},
    'CCDG': {'repo': 'Grassroots-Constitutional-Consensus-2026', 'main': 'mainConstitutionalConsensus.tex'},
    'CGMS': {'repo': 'SMA-Simple-Metric-Aggregation', 'main': 'ARXIV/main_ARXIV.tex'},
    # Udi, 2026-11-12, to Website #1: "I want updated PDF for all including
    # Grassroots Platforms: Beyond Decentralisation"; and to Audit #1, the
    # same day: "GPBD has been published, so show recent PDF".
    'GPBD': {'repo': 'GPBC-Grassroots-Platforms-Beyond-Decentralisation', 'main': 'main_characterisation_ArXiv.tex'},
    # The Calculus, built and published on the branch papers as
    # papers/Calculus.pdf for the auditors' public verification (Udi,
    # 2026-11-28 11:15 UTC, of the auditor's request to publish the Calculus
    # PDF on the GLP papers branch: "huh? you have access to the repo").
    # Its main file is anonymous, so no author is named.
    'Calculus': {'repo': 'GCC-Grassroots-Contracts-Calculus', 'main': 'main.tex'},
    # The digital paper, on the branch papers for the auditors, who close a
    # finding when its correction is in a PDF there (Udi, 2026-12-29 22:33 UTC,
    # "yes, with anonymous authors", copied to Website T11 by the coordinator).
    # It is built only while its main file is anonymous (ANONYMOUS_ONLY), and
    # the site does not serve it (BRANCH_ONLY).  IVMAT has the same yes and
    # comes here when its thread names the commit to build from.
    'Digital': {'repo': 'DigitalRealisation-of-Grassroots-Contracts', 'main': 'main.tex'},
    # GGGA is not built: "GGGA is but a draft, so dont show it" (Udi,
    # 2026-11-12, to Audit #1, reported by Audit #1).
})
# Papers whose PDF is published only with anonymous authors: tools/papers_sync.py builds none from a main file that is not anonymous.
ANONYMOUS_ONLY = {'Digital', 'IVMAT'}
# Papers that the auditors read on the branch papers: tools/papers_publish.py puts the text of each one's PDF beside it, <NAME>.txt, since they cannot open a PDF there (Audit T13, 2026-12-29 23:03 UTC).
TEXT_TOO = {'Calculus', 'Digital'}
# Papers whose PDF is on the branch papers of GLP and not on the site: tools/build.py leaves them out.
BRANCH_ONLY = {'Digital', 'IVMAT'}
for _d, _p in {'GSC': 'GSC', 'GC': 'GC', 'GB': 'GB', 'SGC': 'SGC'}.items():
    BY_DIR[_d].setdefault('pdf', _p)


def pdf_name(d):
    """The served PDF's name for the paper in directory d."""
    return BY_DIR.get(d, {}).get('pdf', d)


def arxiv_of(d):
    """The arXiv identifier of the paper in directory d, a contract's paper
    or a foundational one, or None."""
    if d in BY_DIR:
        return BY_DIR[d].get('arxiv')
    return next((f.get('arxiv') for f in FOUNDATIONAL if f.get('dir') == d), None)


def updated(v, name, served_pdfs, st):
    """Add to the citation v of a paper on arXiv the link to its PDF as
    Updated, with the date of its source's last change, where the PDF is
    served and the source has changed since the latest arXiv version."""
    if name in served_pdfs and st.get('ahead'):
        v['updated'] = f'papers/{name}.pdf'
        v['updated_on'] = st.get('changed', '')[:10]


def built(v, name, served_pdfs, st):
    """Add to the citation v of a foundational paper the link to the PDF
    the site builds of it: as Updated beside arXiv where the source is ahead
    of it, and for a paper not on arXiv always, with its date."""
    if 'arxiv' in v:
        updated(v, name, served_pdfs, st)
    elif name in served_pdfs:
        v['pdf'] = f'papers/{name}.pdf'
        if st.get('changed'):
            v['pdf_on'] = st['changed'][:10]


def anonymous(v, st):
    """A paper not on arXiv whose main file is anonymous, its document class
    given the option anonymous, is by Anonymous: its authors are not yet
    determined, and the site names no one (Udi, 2026-11-25 10:27 UTC: "author
    is anonymous, why did you list my name? correct for all papers.  anonymous
    also means author list not determined yet").  tools/papers_sync.py records
    it, 'anonymous' in its state of the paper."""
    if st.get('anonymous') and 'arxiv' not in v:
        v['authors'] = 'Anonymous'


def load_state(papers_dir):
    """What tools/papers_sync.py recorded of each paper: the date of its
    source's last change, and for a paper on arXiv the date of its latest
    version there and whether the source is ahead of it."""
    try:
        with open(os.path.join(papers_dir, 'state.json')) as f:
            return json.load(f)
    except (OSError, ValueError):
        return {}


def key_of(owner_line):
    """The paper the % Owner line of a contract names, by its key in BY_DIR, or None."""
    m = re.search(r'/Grassroots/([A-Za-z0-9_-]+)/', owner_line or '')
    if m and m.group(1) in BY_DIR:
        return m.group(1)
    # A contract adopted from the Calculus may name its paper after its
    # project, in parentheses: '% Owner: Currencies (GC).'
    m = re.match(r'% Owner:\s*[A-Za-z0-9_-]+\s*\(([A-Za-z0-9_-]+)\)', owner_line or '')
    return m.group(1) if m and m.group(1) in BY_DIR else None


def paper_of(owner_line, served_pdfs=(), state=None):
    """The citation of the paper the % Owner line names: title, authors, and an arXiv identifier, or a served PDF (papers/<X>.pdf, where built) with its state; a contract with no paper says so."""
    k = key_of(owner_line)
    if k is None:
        return {'title': '', 'authors': '', 'state': 'no paper' if re.search(r'No paper', owner_line or '') else 'in preparation'}
    return cite_of(k, served_pdfs, state)


def cite_of(d, served_pdfs=(), state=None):
    """The citation of the paper in directory d, a contract's paper or a foundational one, or None."""
    if d not in BY_DIR:
        f = next((f for f in FOUNDATIONAL if d in (f.get('dir'), f.get('key'))), None)
        if f is None:
            return None
        v = {k: x for k, x in f.items() if k not in ('dir', 'key')}
        if 'dir' in f:
            built(v, pdf_name(f['dir']), served_pdfs, (state or {}).get(f['dir'], {}))
            anonymous(v, (state or {}).get(f['dir'], {}))
        return v
    v = dict(BY_DIR[d])
    st = (state or {}).get(d, {})
    anonymous(v, st)
    # A paper of ONLY_SOURCES is titled as its main file is, where papers_sync recorded it.
    if d in ONLY_SOURCES and st.get('title'):
        v['title'] = st['title']
    name = v.pop('pdf', None)
    served = name is not None and name in served_pdfs
    if 'arxiv' in v:
        # Updated: the source has changed since the latest arXiv version.
        updated(v, name, served_pdfs, st)
    elif name is not None:
        v.setdefault('state', 'in preparation')
        if served:
            v['pdf'] = f'papers/{name}.pdf'
            if st.get('changed'):
                v['pdf_on'] = st['changed'][:10]
    return v


# The foundational papers, those with no contract of their own (Udi,
# 2026-11-09, choosing them, and 2026-11-11, taking Coordination's list of
# ten published and two in preparation), listed under Foundational Papers on
# the site; titles, authors, venues and arXiv identifiers as Bib-Grassroots
# has them (Code #27, 2026-11-11, at its pull of 14:53 UTC), a paper not in
# it as its main file has it; and, where the site builds its PDF, its
# project's directory, the key of its source in SOURCES.  2301.04391 is the
# extended version of the DISC 2023 brief announcement, the only entry
# Bib-Grassroots has; the arXiv numbers of 2306.13941 and 2005.06261 are
# Coordination's Appendix A's, their entries carrying none.  A paper whose
# PDF the site does not build and which a project holds is named by 'key',
# the name tools/directories.py's PROJECTS knows it by, as 'dir' is of one it
# builds.
FOUNDATIONAL = [
    {'dir': 'GLP-Spec', 'title': 'GLP: A Grassroots, Multiagent, Concurrent, Logic Programming Language for AI', 'authors': 'Ehud Shapiro', 'arxiv': '2510.15747'},
    {'dir': 'TGLP', 'title': 'Types for Grassroots Logic Programs', 'authors': 'Ehud Shapiro', 'arxiv': '2601.17957'},
    {'dir': 'IGLP', 'title': 'Implementing Grassroots Logic Programs with Multiagent Transition Systems and AI', 'authors': 'Ehud Shapiro', 'arxiv': '2602.06934'},
    {'dir': 'VMAT', 'title': 'Volition-Guarded Multiagent Atomic Transactions: Describing People and their Machines', 'authors': 'Andy Lewis-Pye and Ehud Shapiro', 'arxiv': '2604.25596'},
    {'dir': 'vGLP', 'title': 'Volition Elicitation: Operational Semantics for People and Their Machines', 'authors': 'Idit Keidar and Ehud Shapiro', 'arxiv': '2607.14138'},
    {'dir': 'sGLP', 'title': 'sGLP: Simulating People with Stochastic Agents', 'authors': 'Ehud Shapiro', 'arxiv': '2610.14738'},
    {'dir': 'CGP', 'title': 'Characterising Global Platforms: Centralised, Decentralised, Federated, and Grassroots', 'authors': 'Ehud Shapiro', 'arxiv': '2511.03286'},
    {'dir': 'GPAT', 'title': 'Grassroots Platforms with Atomic Transactions: Social Graphs, Cryptocurrencies, and Democratic Federations', 'authors': 'Ehud Shapiro', 'arxiv': '2502.11299', 'venue': 'Theoretical Computer Science, 2026'},
    {'dir': 'SPM', 'title': 'Securing People and their Machines Against Major Faults', 'authors': 'Ohad Eitan, Idit Keidar and Ehud Shapiro', 'arxiv': '2607.02304', 'venue': 'SSS 2026, to appear'},
    {'dir': 'DSA', 'title': 'Digital Speech Acts Retain Control of Copyright with People, Not Platforms', 'authors': 'James Golike and Ehud Shapiro', 'arxiv': '2606.19263'},
    {'dir': 'Federation', 'title': 'Grassroots Federation: Fair Democratic Governance at Scale', 'authors': 'Nimrod Talmon and Ehud Shapiro', 'arxiv': '2505.02208', 'venue': 'AAMAS 2026'},
    {'dir': 'CCDG', 'title': 'Constitutional Consensus', 'authors': 'Idit Keidar, Andrew Lewis-Pye and Ehud Shapiro', 'arxiv': '2505.19216'},
    {'dir': 'CGMS', 'title': 'Constitutional Governance in Metric Spaces', 'authors': 'Ehud Shapiro and Nimrod Talmon', 'arxiv': '2605.13362', 'venue': 'ADT 2026, to appear'},
    {'title': 'Grassroots Distributed Systems: Concept, Examples, Implementation and Applications (Brief Announcement)', 'authors': 'Ehud Shapiro', 'arxiv': '2301.04391', 'venue': 'DISC 2023'},
    {'title': 'Grassroots Social Networking: Serverless, Permissionless Protocols for Twitter/LinkedIn/WhatsApp', 'authors': 'Ehud Shapiro', 'arxiv': '2306.13941', 'venue': "OASIS '23"},
    {'title': 'A Grassroots Architecture to Supplant Global Digital Platforms by a Global Digital Democracy', 'authors': 'Ehud Shapiro', 'arxiv': '2404.13468', 'venue': "DAWO '24"},
    {'title': 'Digital social contracts: A foundation for an egalitarian and just digital society', 'authors': 'Luca Cardelli, Liav Orgad, Gal Shahaf, Ehud Shapiro and Nimrod Talmon', 'arxiv': '2005.06261', 'venue': 'First International Forum on Digital and Democracy, 2020'},
    {'title': 'Multiagent Transition Systems for Composing Fault-Resilient Protocol Stacks', 'authors': 'Ehud Shapiro', 'arxiv': '2112.13650'},
    {'title': 'Grassroots Flash: A Payment System for Grassroots Cryptocurrencies', 'authors': 'Andrew Lewis-Pye, Oded Naor and Ehud Shapiro', 'arxiv': '2309.13191'},
    {'title': 'The Blocklace: A Byzantine-repelling and Universal Conflict-free Replicated Data Type', 'authors': 'Paulo Sérgio Almeida and Ehud Shapiro', 'arxiv': '2402.08068'},
    {'title': 'Cordial Miners: A Family of Simple and Efficient Consensus Protocols for Every Eventuality', 'authors': 'Idit Keidar, Oded Naor and Ehud Shapiro', 'arxiv': '2205.09174', 'venue': 'DISC 2023'},
    {'title': 'Morpheus Consensus: Excelling on trails and autobahns', 'authors': 'Andrew Lewis-Pye and Ehud Shapiro', 'arxiv': '2502.08465', 'venue': 'OPODIS 2025'},
    {'title': 'Federated Assemblies', 'authors': 'Daniel Halpern, Ariel D. Procaccia, Ehud Shapiro and Nimrod Talmon', 'arxiv': '2405.19129', 'venue': 'AAAI 2025'},
    {'key': 'GGGA', 'title': 'Grassroots Governance of Grassroots Apps', 'authors': 'Anonymous', 'state': 'in preparation'},
    # The papers not on arXiv of the projects that have no other paper on the
    # site (Udi, 2026-11-14, to Website #2), each by its project's name as
    # 'key', with the title and authors its main file has (Website #2,
    # 2026-11-14, from each repository's main as Coordination #16 named it);
    # a main file whose author is empty or a placeholder ("Friends" in IVMAT's,
    # "Anonymous Author(s)" in GPW's, none in Secure-GLP's) gives no authors.
    {'key': 'GBM', 'title': 'Grassroots Business Models', 'authors': 'Ehud Shapiro', 'state': 'in preparation'},
    {'key': 'CFRI', 'title': 'Composing Fault-Resilient Implementations', 'authors': 'Anonymous', 'state': 'in preparation'},
    {'key': 'IVMAT', 'title': 'Implementing Grassroots Contracts with Volition-Guarded Two-Phase Commit', 'authors': '', 'state': 'in preparation'},
    {'key': 'GFWC', 'title': 'Grassroots Federation Without Consensus', 'authors': '', 'state': 'in preparation'},
    {'key': 'CDWC', 'title': 'Constitutional Democracy Without Consensus', 'authors': '', 'state': 'in preparation'},
    {'key': 'GW', 'title': 'The Grassroots Web: A Personal Website on Your Smartphone', 'authors': 'Anonymous', 'state': 'in preparation'},
    {'key': 'Secure-GLP', 'title': 'Secure GLP: Executing Digital Social Contracts without Consensus', 'authors': '', 'state': 'in preparation'},
    {'key': 'P99', 'title': 'Solving the Ninety-Nine Prolog Problems in Grassroots Logic Programming, with Measured Effort', 'authors': 'Anonymous', 'state': 'in preparation'},
    {'key': 'DDD', 'title': 'Digital Speech Acts Dissolve Orphaned Disinformation', 'authors': 'Ehud Shapiro', 'state': 'in preparation'},
    {'key': 'KYC', 'title': 'Making Digital Speech Accountable', 'authors': 'Anonymous', 'state': 'in preparation'},
    {'key': 'LBM', 'title': 'Location-Based Matching for Digital Cooperatives', 'authors': '', 'state': 'in preparation'},
    # 'url': the version a venue publishes, linked from the state (Udi,
    # 2026-11-12, to Website #1).
    {'dir': 'GPBD', 'title': 'Grassroots Platforms: Beyond Decentralisation', 'authors': 'Andrew Lewis-Pye and Ehud Shapiro', 'state': 'accepted at DeTaP 2026',
     'url': 'https://blockchain-technology-lab.github.io/DeTaP/papers/GPBD__Grassroots_Platforms_Beyond_Decentralisation.pdf'},
]


def foundational(served_pdfs=(), state=None, but=()):
    """The foundational papers' citations, each with the link to its PDF as
    Updated where its source is ahead of arXiv, as a contract's paper has it;
    less those named in but, by 'dir' or 'key', which the site lists with
    their projects."""
    out = []
    for f in FOUNDATIONAL:
        if f.get('dir') in but or f.get('key') in but:
            continue
        v = {k: x for k, x in f.items() if k not in ('dir', 'key')}
        if 'dir' in f:
            built(v, pdf_name(f['dir']), served_pdfs, (state or {}).get(f['dir'], {}))
            anonymous(v, (state or {}).get(f['dir'], {}))
        out.append(v)
    return out
