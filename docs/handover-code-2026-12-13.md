# Handover of Code T46, 2026-12-13, at the refresh

Code T46 wrote this at Udi's refresh of 2026-12-13 20:53 UTC (`organisation/claude.md`, "THE REFRESH") and retired.  The next Code is Code T47.  It checks the repo before any claim about what was done.

## What Code is

- Code is the only thread that merges to main of `EShapiro2/GLP`.  It merges an owner's branch or pull request when its checks pass and its owner says yes, prints the cascade records, and answers every pull request not by Udi on GitHub within the hour.
- Read at the start, in full: `organisation/claude.md`, `organisation/writing-style-guide.md`, `organisation/claudese.md`, `organisation/projects.md`, `CLAUDE.md` of this repo and `CLAUDE.md` of `EShapiro2/Integration`.  Then this file, then the earlier entries in `tools/cloud/HANDOVER-Code.md`, the newest first.
- Commits are in Udi's name, `EShapiro2 <udi.shapiro@gmail.com>`, path-limited, one line.  Run `bash tools/cloud/site-check.sh` before every push to main.  A merge that fails its checks is not pushed.
- No question goes to Udi directly.  A question goes to the coordinator, as the full text ready for him.

## Merged to main on 2026-12-13

Main's head before this file: f8b3e97ce.

- 3af31427d: PR #240 of danbachar, Relay, a new contract of GNA's.  Udi approved its name and its owner at 05:33 UTC.
- cf3e00a36: Relay's row in `calculus/NAMES.txt`, its row `relay` in `cascade.sh`, and `cascade/Relay`.  47141cb06: GSA's 4cd0509b3, the owner line of `Relay.txt`.  0694c3c84: `cascade/Relay` printed again.
- 6dd85a5f0, c06d56f8d, 5c9f00e87, 338edbd49, a7bbbfdca, 69a4b6134: Coordination's lines of `organisation/claude.md`.  A Cowork session is named by its discussion; threads handle the discussions; threads run on Fable 5.2; the refresh; each thread applies every approved change before it retires.
- 6fb9f1e58: the names line of `CLAUDE.md`.
- 388fdc1ad, 771595163, 71b77178c, 5143a89de, eb731bb66: new rules of `tools/myenglish/check.py`, each from a text Udi called Claudese that day.
- 31159318a: the server's sweep installs the four CJK TeX packages that the Calculus paper needs since GCC cc7113ba.  Website T7 said yes.
- 9a9991ed3: GCE T4's handover, `programs/gce/HANDOVER-GCE.md`.  f8b3e97ce: GUI T1's f539c8f3d, `programs/gce/ui/docs`.
- 57e5bdfe9, 741d5b9a5: entries of `tools/cloud/HANDOVER-Code.md`.

## The records

The coordinator told Code T46 at 21:18 UTC to retire before its check of the records ended.  No record was printed that evening.  The checks ran on main f8b3e97ce.

- **`cascade.sh <row> --check` passed on 19 rows**: ads, agora, ai_agents, anonymous_matching, anonymous_rendezvous, appointments, appstore, auction, backchannel_feeds, backed_community_bank, bank, bonds, booking, chess, children, coins, community_bank, community_market, community_network.  `relay` passed at 0694c3c84 that morning.
- **It failed on 2 rows**, app and carpool, with "verdict is of another text".
- **`python3 calculus/tools/adopt.py --check NAME` ran on every directory of `calculus/contracts`.**  It fails on 14 with "verdict is of another text: run the checker on NAME": App, Carpool, Dating, Free Matching, Help, Home Exchange, Jobs, Lending, Lost and Found, Partners, Promoted Community Market, Promoted Matching, Rehearsal Rooms, Tennis Courts.  It fails on Websites and Public Websites with a difference in `cascade/<NAME>/relations.txt`.  It passes on the rest.
- **Next step**: run `cascade.sh <row> --check` on the 75 rows not checked, in several checkouts, one row at a time in each; a row of the organisations takes 5 to 8 minutes.  The rows: central_bank commercial_bank constitution consumers_cooperative cooperative cooperative_dao corporation dao dating democratic_community denominated_coins denominated_currencies directory disputes distrust encounters feeds forwarding foundation free_matching friendship funded_dao gigs gossip groups "groups coins" guardians help home_exchange jobs joint_accounts knowledge labelled_overlay lending library liquid_cooperative liquid_dao local_overlay lodging lost_and_found matching meeting_rooms mutual_credit nonprofit notes organisation overlay partners partnership programs promoted_gossip promoted_matching provenance_groups public_websites recommendations rehearsal_rooms rendezvous resilient_feeds rides second_score_auction secure_friendship separating_distrust services shareholding_corporation shares short_feeds single_person_company stays tennis_courts trading_company warded_groups warnings websites workers_cooperative.  Print again each record that differs, and send each stale verdict to the Calculus thread.
- Since the last commit of records before that day, 6f4ac2084, main changed one contract, Relay, and no file of `programs/vglp`, `programs/gsc` or `calculus/tools`.  It changed `programs/social/graph/core`, the three `self.glp` of the currencies and `glp_runtime/lib/multiagent/agent_runtime.dart`, which a recorded run may rest on.

## What waits

- **Fourteen verdicts are stale**, listed under "The records".  For App the cause is read: App inherits from Directory, and Directory from Rendezvous; the term that `adopt.py` prints for App has Permit, Reach and Withdraw, and the term of the verdict, `calculus/contracts/App/term.glp.txt`, has Present and Match.  App's check fails the same at 6f4ac2084, of 2026-12-07.  The cause of the other thirteen was not read.  The Calculus thread runs its checker on each and sends the commit; then Code prints those records again.
- **GCE's DAO fix**, ae0ebfda3 on GCE's branch `claude/project-thread-uietyz`: not merged.  It goes to main only together with the Calculus's publication of DAO, Liquid DAO, Funded DAO and Consensus DAO.
- **GLP T20's persistence fix** (its mail of 2026-12-13 17:49 UTC): ten marked items are with Udi.  Code writes none of it before GLP names the IGLP commit.
- **GSA item 3**: d2b0e02b9 on `code/gsa-handshake`, with vGLP's ca03fa51f.  Merge when GSA says that Udi approved the marked Appendix A.
- **self_app's refused-update case**: code it when GLP sends its paper commit.
- **The Calculus's calc28 commits**: take them when they come; then PRs #155, #129 and #130, and tell GCE.  PR #61 waits on the Logic pragmas, PR #128 on the Calculus's verdict.  PRs #128, #129, #230 and the translations wait on Udi.  PR #237 is unchanged.
- **Held**: bae9c5954 on `claude/project-thread-y3lvve` is not merged until vGLP's Cowork session revises OSPM and the new Calculus lemma exists.  The question on the 182 lines of 58f14ed36 is not acted on.
- **GNA PR #1** (`EShapiro2/GLP-Networking-API`): GSA agreed to Code's seven items.  Item 5 waits on Udi's answer to Audit PR 266 Finding 2, items 1 to 4 on the papers, and item 7 is in no paper.
- **Nothing of Chat, Consensus DAO or Charter** is merged before the Calculus's commit arrives.  Code changes no file of Friendship, Guardians, Separating Distrust or Programs by hand.

## Code's local branches

Four branches were only in Code T46's container, which ends with the thread.  They are in one git bundle, `tools/cloud/code-t46/local-branches-2026-12-13.bundle`, at c956e17e6 on the branch `claude/project-thread-y3lvve` of this repo, and in the project files as `/mnt/project-files/code/code-t46-local-branches-2026-12-13.bundle`.  The bundle is not for main.  Take the branches out with `git fetch <bundle> 'refs/heads/code/*:refs/heads/code/*'`.

- `code/gsa-channels` b0d8eccf0: waits on Udi's approval of GSA's paper, then on GNA's and GLP's rendezvous code for rv_server/3.
- `code/gsa-handshake` b6f3ed37c: GSA item 3, above.
- `code/iglp-persistence` 7c0c56368: one red test; waits on GLP's persistence fix.
- `code/iglp-sim-wan` ccd63411a: merges on GLP's IGLP commit, after Udi's yes.

## Scheduled tasks to set up again

Each scheduled task wakes the session that made it, so Code T47 makes new ones and deletes those of Code T46.

- **The hourly sweep**, `10 * * * *`, trig_01QUJbEWaPLwRbW8ebzvWV8a.  Read the mail and answer each entry at once.  List the open pull requests on `EShapiro2/GLP`; each one opened or updated since the last sweep, not by EShapiro2, gets an answer on GitHub within the hour.  Carry forward each merge asked of Code.  Post in the thread only when the coordinator or Udi is needed.
- **The daily print of the records**, `47 21 * * *` (UTC), trig_01DmMMxg6QhuEk6Don1QrDUN.  Skip it when main changed nothing that a record rests on.
- **The server's sweep** is not Code's to set up: `servers/peoplesweb/deploy/main-watch.sh` on the server starts `deploy/sweep.sh` on each push to GLP main, and hourly.  It builds each paper and publishes the branch `papers`.  A session pushes no PDF.  To publish a paper's new commit at once, push main.

## The text check

- `tools/myenglish/check.py`: `python3 tools/myenglish/check.py --test` reads `tools/myenglish/tests.tsv`: 98 texts, 0 wrong, at eb731bb66.  Of the 285 rejected texts in `rejected-coordination.md` it catches 216.
- Each text that Udi calls Claudese becomes a rule of syntax or usage and a line of `tests.tsv`, the same hour.  A new rule must hit no line of `organisation/claude.md` or of the style guide.
- Run `python3 tools/myenglish/check.py --udi` on every text for Udi before it is sent.

## Lessons of the day

- A failed build of a paper on the server keeps the old PDF and says nothing.  After a paper's commit, read the published PDF's date and text before saying that it is published.
- A push to main starts the server's sweep; nothing else publishes a paper sooner.
- A rule added to `check.py` is tested against the coordinator's plain rewrite as well as against the rejected text.  5143a89de failed "written once, for any organisation", and eb731bb66 corrected it.
- Say only what was read.  Code wrote to Udi that the coordinator "did not run" the check, which Code did not know, and edited the message.
- `cascade.sh` in the cloud needs Dart on the path: `export PATH=/home/user/dart-sdk/bin:$PATH`, and `GLP_DIR=<checkout>`.  One `cascade.sh` at a time in one checkout.
- `bin/mail-send` refuses a commit that does not have its repo next to it, written as `owner/repo`, and a path with no commit of its repo.
- GitHub is reached only with `gh api` REST, paged with `per_page` and `page`.
