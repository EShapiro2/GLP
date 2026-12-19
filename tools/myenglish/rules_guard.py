#!/usr/bin/env python3
"""rules_guard.py --- fail a commit that removes or rewords a line of Udi's rules without his approval
(Udi, 2026-11-28 22:42 UTC: no session deletes, shortens or rewords a rule of Udi's without his yes to the
marked change; Coordination #19, 2026-11-28 22:43 UTC, to Code).

    python3 -I tools/myenglish/rules_guard.py [BASE]      the commits BASE..HEAD, BASE by default GUARD_BASE

The files are FILES, below: organisation/claude.md, organisation/writing-style-guide.md, organisation/claudese.md,
and since 2026-12-14 the files of the slim set of rules, udi.md, papers.md, contracts.md, code.md, mail.md, sessions.md
and repos.md, and wrong-and-right.md where it exists.  A
commit that only adds lines to them passes.  A commit that removes or changes a line of one of them (a
changed line is a removed line and an added one) passes only if its message names Udi's approval:
"(Udi, <date> <time> UTC" or "Udi approved".  A removed blank line does not count.  A merge commit is not
read: the commits it brings are.  It prints each failing commit with its removed lines and exits 1; 0 if none.
"""
import re
import subprocess
import sys

FILES = ['organisation/claude.md', 'organisation/writing-style-guide.md', 'organisation/claudese.md',
         # the slim set of rules (Coordination T22, 2026-12-14 05:50 UTC): the rules of each act
         'organisation/udi.md', 'organisation/papers.md', 'organisation/contracts.md', 'organisation/code.md',
         'organisation/mail.md', 'organisation/sessions.md', 'organisation/repos.md',
         # Section 41 of the style guide, where Coordination moves it beside claudese.md
         'organisation/wrong-and-right.md']
# The commit that wrote the rule; the commits before it are not read.
GUARD_BASE = 'a33a8ce86'
APPROVAL = re.compile(r'\(Udi, \d{4}-\d{2}-\d{2}[ T]\d{1,2}:\d{2}|\bUdi approved\b')


def git(*args):
    return subprocess.run(['git'] + list(args), capture_output=True, text=True)


def main(argv):
    base = argv[1] if len(argv) > 1 else GUARD_BASE
    if git('cat-file', '-e', base + '^{commit}').returncode != 0:
        git('fetch', '-q', '--deepen=500', 'origin')
    if git('cat-file', '-e', base + '^{commit}').returncode != 0:
        print('rules_guard: the base %s is not in this clone\'s history; fetch more history and run again' % base)
        return 2
    if git('merge-base', '--is-ancestor', base, 'HEAD').returncode != 0:
        print('rules_guard: the base %s is not an ancestor of HEAD' % base)
        return 2
    commits = git('rev-list', '--no-merges', '--reverse', '%s..HEAD' % base, '--', *FILES).stdout.split()
    bad = 0
    for c in commits:
        msg = git('log', '-1', '--format=%B', c).stdout
        diff = git('show', '--format=', '--unified=0', c, '--', *FILES).stdout
        removed, f = [], None
        for l in diff.split('\n'):
            if l.startswith('--- '):
                continue
            if l.startswith('+++ '):
                f = l[6:] if l.startswith('+++ b/') else l[4:]
                continue
            if l.startswith('-') and l[1:].strip():
                removed.append('%s: %s' % (f, l[1:][:160]))
        if removed and not APPROVAL.search(msg):
            bad += 1
            print('rules_guard: %s removes or rewords %d line%s of Udi\'s rules, and its message names no approval of his: %s'
                  % (c[:10], len(removed), '' if len(removed) == 1 else 's', msg.split('\n')[0][:120]))
            for r in removed[:10]:
                print('    - ' + r)
    print('rules_guard: %d commit%s read since %s, %d failing' % (len(commits), '' if len(commits) == 1 else 's', base, bad))
    return 1 if bad else 0


if __name__ == '__main__':
    sys.exit(main(sys.argv))
