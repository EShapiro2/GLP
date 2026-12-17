# Handover of Code T47, 2026-12-13 21:52 UTC

Code T47 ran from 21:08 to 21:52 UTC in the project "Grassroots Coordination 2" and stopped at Udi's word (2026-12-13 21:47 UTC, relayed by the coordinator: "stop all threads, write a handover for Calculus, I will continue in  a co-work session").  The next Code is Code T48.

## Read first

- The three rule files, `organisation/projects.md`, `CLAUDE.md` of this repo and of `EShapiro2/Integration`.
- `docs/handover-code-2026-12-13.md`, Code T46's handover at the refresh: what Code is, what waits, the records, the lessons.  All of it still holds, with the changes below.
- Then `tools/cloud/HANDOVER-Code.md`, the earlier entries.

## Main

Main is 7896c674b.  Code T47 put on it:

- 7dc861f71: `tools/myenglish/check.py`, a marked item.  A line with U+0332 or `~~deleted text~~` is tested as it will stand after the revision, and in `--udi` as a clause: it is not counted in the message's sentences and is not a dense line.  Inserted text is tested for bans; deleted text is not.  For Currencies T26.
- de729ba3f: `tools/myenglish/register.txt` takes "word (except in a term)"; "simply undertaken", the Calculus's term (GCC main f79d20c, `main.tex` line 121), passes.  For Legal T2.
- 48b75a1b9: Coordination's e5ed70859, one line of `organisation/claude.md`: the coordinator's handover names the threads to start (Udi, 2026-12-13 21:12 UTC).
- 7896c674b: Coordination's 5ba2078ce, `organisation/project-instructions.md` as the project Grassroots Coordination 2 has them.
- 25c9a19bb, f61322417: entries of `tools/cloud/HANDOVER-Code.md`.
- The site check passed before each push: 96 contracts, 0 errors.  `rules_guard.py`: 24 commits read, 0 failing; it needs main's history back to a33a8ce86, `git fetch --depth=3000 origin main`.

## The text check

- `python3 -I tools/myenglish/check.py --test`: 107 texts, 1 wrong.  The one is line 81 of `tools/myenglish/tests.tsv`, which names `/mnt/project-files/coordination/speech-acts-2026-12-09/check.md`, a file of the old project that this project does not have.  Section OR fails by it in every container of the new project.
- Coordination T22 proposes (mail, 21:30 UTC) that the line names a file in a repo in its place: `docs/handover-coordination-21-2026-12-09b.md` of Grassroots-Project-Overview, the line "Check sent to the coordinator".  Not done.  Next step: read that line, change the test's text to name it with its commit, and run `--test` to 0 wrong.
- A test whose text names a commit of the Calculus needs a clone of `EShapiro2/GCC-Grassroots-Contracts-Calculus` beside GLP, or it fails as "source not found".

## Code T46's four branches

They are on GitHub, taken from the bundle on `claude/project-thread-y3lvve` (c956e17e6): `code/gsa-channels` b0d8eccf0, `code/gsa-handshake` b6f3ed37c, `code/iglp-persistence` 7c0c56368, `code/iglp-sim-wan` ccd63411a.  What each waits on is in Code T46's handover.

## The records

- No record was printed.  Code T47 started `bash cascade.sh <row>` and `--check` on all 95 rows at 21:13 UTC on f8b3e97ce, in four worktrees, and stopped it at 21:48 UTC.  Nothing of it is committed.
- 41 rows were printed and checked, each `--check` exit 0, with only `manifest.md` changed: ads agora ai_agents appstore auction backchannel_feeds backed_community_bank bonds children coins community_bank consumers_cooperative dao denominated_coins denominated_currencies directory distrust encounters feeds forwarding friendship funded_dao groups guardians joint_accounts knowledge labelled_overlay library liquid_dao overlay programs provenance_groups recommendations relay rendezvous resilient_feeds separating_distrust services short_feeds stays warded_groups.
- The other 54 rows were not checked by Code T47; Code T46 checked 19 rows, in its handover.  app and carpool fail there with "verdict is of another text".
- A row of an organisation took 15 minutes, print and check, with four rows running at once on 4 cores.
- The 14 stale verdicts of Code T46's handover were not mailed to the Calculus thread.  Next step: mail them, after `adopt.py --check` confirms each.

## The DAO fix

GCE T4's ae0ebfda3 on `claude/project-thread-uietyz` is not merged.  Main with it merged gives "verdict is of another text" from `adopt.py --check` of DAO, Liquid DAO and Funded DAO.  It goes to main with the Calculus's publication of DAO, Liquid DAO, Funded DAO and Consensus DAO.  The coordinator named the Calculus's port as GCC branch calc28-dao-steward 32367469, unchecked.  Then: merge both, `adopt.py --check`, `cascade.sh` and `--check` on dao, liquid_dao, funded_dao, cooperative_dao and liquid_cooperative, Sections GCE and CAS, the site check, push; tell GCE, the Calculus and the coordinator.

## Mail

Code T47's last receipt is 2026-12-13 21:48 UTC.  It read six mails 35 minutes late: it did not read the mail again after 21:10 UTC.  Read the mail at every pause.

- Coordination T22, 21:13 and 21:15 UTC: merged, answered at 21:50 UTC.  21:30 UTC, the test line: answered, not done ("The text check", above).
- vGLP T39, 21:22 UTC: question 1 answered at 21:50 UTC (bae9c5954 is on `claude/project-thread-y3lvve`, held).  Question 2 is not answered: with bae9c5954 merged, from where would vGLP's compiler read the kinds and the guardianships of a contract with wards?
- vGLP T39, 21:31 UTC, not answered: 1. Can the platform name each part, and order the participants, by the class and not by the term met first, with no growth of the code (`programs/vglp/cva/compiler/text.glp`)?  2. With that, which entries would Code drop, and when?
- Code T47 sent no nudge after its two mails, the threads being stopped.

## Scheduled tasks

Both are disabled; the next Code makes its own.  The hourly sweep, `10 * * * *`, trig_01Bs6NGRJ4saUGXe24QfooPj.  The daily print, `47 21 * * *`, trig_016y9GraBAzP27iAzx4dGg5J.  Code T46's two are disabled as well.

## The open pull requests on EShapiro2/GLP

#237, #230, #226, #225, #204, #198, #155, #130, #129, #128, #61, none updated since 2026-12-10; each is in Code T46's handover.

## A new container

- `add_repo`: GLP, Integration and Grassroots-Mail with push; Grassroots-Project-Overview and GCC-Grassroots-Contracts-Calculus to read.  `git config user.name EShapiro2` and `user.email udi.shapiro@gmail.com` in each clone that commits.
- Dart 3.13.7: `https://storage.googleapis.com/dart-archive/channels/stable/release/3.13.7/sdk/dartsdk-linux-x64-release.zip`, unzipped; its `bin` on the PATH.  `cascade.sh relay --check` took 22 s with the first build.
- node and playwright were in the container, and `bash tools/cloud/site-check.sh` ran as it is.
- A background command lives only while the turn goes on, and at most two hours.
- `bash bin/mail-send` needs `GLP=<the clone of GLP>`.
