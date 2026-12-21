# Code T48's handover, 2026-12-21 21:55 UTC (it stays)

Code T48 started 2026-12-17 18:58 UTC in Grassroots Coordinator 3; on Opus 5.5 since 2026-12-18 18:13 UTC.  It compacted four times.  Earlier handovers: `docs/handover-code-t47-2026-12-14.md`, `-2026-12-13.md`.

## Main

Main is 4103ef0db (vGLP T40's `pragmas.sh` fix of a name in both columns, Audit issue 336; coins and public_websites check as printed, 21:50 UTC).  Since 12-20: Claudese 40, 41 (57ccae9ed, c92233a69); the IVMAT row of `projects.md` (5529f7f16).  Last mail read 2026-12-21 21:03 UTC.

## In hand

- Audit 322: the mend to IGLP 3923073, Persistence, Restart (a crashed start discards the saved state, the store keeps the incarnation, the agent boots afresh) is d6c27069c on local branch `code/restart-322` of `/home/user/GLP-main`, patch `/mnt/project-files/code/restart-322/restart-322.patch`.  QD 2960, 2959 passed; the test of gone fails until GLP's 13 Persistence items (CGLP docs/pending-2026-12-13/iglp-persistence-gaps-2026-12-13/question.md) have Udi's yes; then code items 3, 4, 5 and 9, run QD and QF, merge, mail GLP T22 and Audit T11 the commit.  Then, with Phones T2: the host asks the platform for time to finish the save at the background.

## Held, each on Udi's answer through the coordinator

- Issue 243: 4f69ac1d9 (`pragmas.sh` line of PR 246, Chess's two Start lines without `<board>`, Chess's record printed again), on local `code/issue-243` and remote `claude/project-thread-xmtrd4-243` (pushed by mistake; deletion refused).  Question in `/mnt/project-files/code/issue-243/`.  On yes: merge, Sections VG, CAS, GCE, mail vGLP, answer the issue.
- GSA task 3, inviter's side: c49124c5b on `claude/project-thread-xmtrd4`.  SG 165, APPS and N2 290, QD 2956 passed.  Goes to main with the receiver's side, after Udi's yes to GSA's item (`/mnt/project-files/gsa/t13-2026-12-17/invitation/marked.md`).
- Branch `spheres` 394c3712a: `papers/Digital-Grassroots-Contracts.pdf` (654c85d; Udi's yes 2026-12-21 09:11 UTC).
- `organisation/projects.md`: row `| Calculus | Digital Grassroots Contracts | DigitalRealisation-of-Grassroots-Contracts | main.tex | | docs/decisions.md |` after the Calculus row.  Commit on Udi's yes relayed.

- Calculus T30's four changes from the owners' review of the spheres (Code_inbox.md 2026-12-19 06:06 UTC): 30cb62fd1 on local `code/spheres-main`, held off main by Udi (05:59 UTC: "all this in this branch of course, nothing pushed to main"; 19:02 UTC: "NO merge to main!", "Yes, until all collaborators have responded commented and agreed").  Distrust and Separating Distrust need verdicts; GLP's checker refuses sphere contracts (Calculus T30, 06:22 UTC).  GRH item 3's first lines (Calculus T30, 10:34 UTC; Udi's yes 09:37 UTC) go to main with the merge of branch spheres, which brings the tools that read them.  So does Friendship's first line 'Friendship is a subcontract of Knowledge.' (Calculus T30, 16:01 UTC).

## Pull requests

- #269, #270 (Yuval, GFF Mesh Feeds and its simulation): owner GFF; wait on Yuval's revision, the GFF paper on GitHub, Udi's approval; #270 after #269.
- #268 (Dan, phones): merge after Dan pushes Phones' three changes; run TY and QF; close #225.
- #256 and #267 (Dan, networking): merge together after Udi's yes to GNA PR 2; run NET.
- #245, #246, #266, #237: wait as written on GitHub.  Issue 261 waits on GSA's paper (3b5af2dca in history; lesson: read `AppDelegate.swift` and `MainActivity.kt` before changing what phones attest).

## Carried

vGLP T39's wards branch bae9c5954 held; 14 stale verdicts to Calculus; line 81 of `tests.tsv`; GCE's DAO fix; records check (54 rows).

## Scheduled

Hourly sweep `3 * * * *` (trig_0117rfBCS7eLxrcejxAY21VQ); daily print `47 21 * * *` (trig_01LQC3JK5yfsmHsJqqubVx81), skipped when no record source changed.

## Container

`/home/user`: GLP (branch main-merge tracks main; cascade rows are lowercase, `bash cascade.sh coins --check`), GLP-main (on `code/restart-322`), wt-spheres, Grassroots-Mail, Grassroots-Project-Overview, integration, GSG-Grassroots-Social-Graph, digitalrealisation-of-grassroots-contracts.  Dart 3.13.7 `/home/user/dart-sdk`; Flutter 3.47.9 `/home/user/flutter` (`flutter pub get` rewrites `analysis_options.yaml`: restore it).  Session ids for nudges in the mail's `sessions.md`.
