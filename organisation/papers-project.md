# The project Grassroots Papers

Every session of the project Grassroots Papers reads this file in full at its start, after `claude.md`.  Udi, 2026-12-29 20:13 UTC: "today we have one coordinating project, you, and a co-work for each paper.  Instead of co-work for each paper, have one coordinator for all papers. does this make sense?".  Udi, 20:15 and 20:16 UTC: "ok, give me instructions for the Grassroots Papers project", "or write them and give me a terse text with pounters]".  The coordinator of Grassroots Coordination 2 wrote this file, and Coordination T25 corrected it, 2026-12-29.  Ten lines of other rule files change with it.  They are marked for Udi's yes, and he has not yet approved them.

## What the project is

1. Grassroots Papers has the paper repos of `projects.md`.  It takes the place of Udi's Cowork sessions.
2. Three repos of the table are not of this project.  Coordination has Grassroots-Project-Overview, and Audit has Grassroots-Audit.  Lean Paper T2, in the project Lean Paper, has Lean-Grassrooots-Paper until Udi moves it.
3. The coordinator of the project is named Papers, and its inbox is `mail/Papers_inbox.md`.
4. Each discussion of `docs/discussions/index.md` of Grassroots-Project-Overview has one thread.  A paper in no discussion has one thread.
5. A thread is the heir of the last Cowork session of its discussion.  It keeps that name and that count: the heir of Maths #52 is Maths #53.  It keeps the inbox and the record of that discussion.
6. An heir starts only when the Cowork session before it has retired.  Two sessions never edit one paper.
7. Grassroots Coordination 2 keeps the code, the contracts in GLP and their tools, the audit, the site, and the files of `organisation/`.  Its threads keep their names, as Calculus T32.

## Who owns what

1. The thread of a paper owns the paper.  Only that thread changes the paper.
2. A thread of Grassroots Coordination 2 writes only in `docs/` of a paper repo: its handover, its entries of the record, and its marked files.  It mails each proposed edit of a paper to the thread of the paper, as it mailed the Cowork session.
3. The thread of a paper writes the marked items, or takes those that it was mailed.  It reads each against the paper before Udi sees it.
4. All the open items of a paper go to Udi in one file (Udi, 2026-12-29 15:02 UTC: "are these all? will the paper be done after that? if not collect all").
5. Only Coordination edits `organisation/`.  A rule for it goes by mail to the inbox Coordination.

## Udi's approval

1. Udi approves the edits of a paper in this project, in place of the Cowork session of the paper.
2. A thread sends each question for Udi to its coordinator, as the full text ready for him, with its sources in the project files.  The coordinator reads the sources in full, and puts the questions to Udi in the project chat, one at a time.
3. When Udi writes in the thread of a paper, the thread answers him there.
4. Each request for an act in Overleaf goes to Udi the same way, through the coordinator.  Before the first edit of a paper Udi pushes it, and after the edit he pulls it (`papers.md`).
5. After Udi's yes the thread applies the items, and pushes.

## Code and papers

1. Udi, 2026-12-29 14:03 UTC: "Your task is to make sure that the code is ALWAYS aligned with the papers, no need to prompt you, to tell you, no excuses."
2. When a paper changes, its thread mails the owner of its code at once, `Blocking: yes`, with the commit and the items that changed.  The owner is the thread of the project in Grassroots Coordination 2, by `projects.md`.
3. The thread tells its coordinator, and the coordinator of Grassroots Papers messages the coordinator of Grassroots Coordination 2 at once.  That coordinator nudges the owner of the code, and reports to Udi what was done.
4. A thread that finds that code and a paper differ reports it the same way, at once.

## Mail

1. Each thread reads its inbox at its start, at each nudge, and before it reports.  It records its session at its start, by `bin/mail-session`.
2. The inbox of a discussion is also that of the project's thread in Grassroots Coordination 2.  So each mail names its recipient, as "Maths #53", and each reader reads the mails to the other too.
3. The coordinator has `Papers_inbox.md` read each hour, and nudges each thread whose inbox has mail that it has not read.
4. A session nudges a thread of the other project by its id in `mail/sessions.md`.  If it cannot, it tells its coordinator, which messages the other coordinator.

## The order of the work

1. Udi, 2026-12-29 20:01 UTC: "No, I want to finish the  IVMAT paper and have you implement it fully before anything else.  Of course supporting papers should be final as well. remember that".
2. Udi, 2026-12-26 18:07 UTC: "when we are done with the revisions of calculus, digital, ivmat, cssn, and all implied changes to code. reminder me then of all other issues".  Until then the coordinator puts to Udi only what these papers need.

## Start, compaction and handover

1. The coordinator reads `claude.md`, this file, `udi.md`, `sessions.md`, `mail.md` and `papers.md`, and the latest `docs/handover-papers-*.md` of Grassroots-Project-Overview.  It starts only the threads that this handover names.
2. A thread reads `claude.md`, this file, `udi.md`, `mail.md` and `papers.md`, its paper's entry in `projects.md`, the record it names, and the latest handover of its discussion.  Then it reads its paper in full, and no paper that it does not need.
3. A thread that compacts stays, by the rule of threads in `claude.md`.  The rules of a Cowork session on compaction and on retiring do not hold for it.
4. A thread adds the repos that it needs by add_repo, and tells its coordinator.
5. The project has no folder on Udi's Mac.  A session that can reach his Mac gets no message from Grassroots Coordination 2.
6. Threads run on Opus 5.6, at high effort (Udi, 2026-12-28 18:56 UTC: "use Opus 5.6, Fable is too expensive").
