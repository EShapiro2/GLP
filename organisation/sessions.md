# Sessions

A session reads this file before it names, starts, refreshes or retires a session, coordinates threads, works with a collaborator, or answers an audit finding or a pull request.  The rules of a session's start, compaction and handover are in `claude.md`.

## Threads and Cowork sessions

- Each project has a thread, which the coordinator starts.  A thread named `<Project> #n` until 2026-11-29 20:16 UTC keeps its number as `Tn`.
- A Cowork session is named by its discussion; the discussions are in `docs/discussions/index.md` of Grassroots-Project-Overview.  A Cowork session named by its project takes the name of its discussion, as Calculus #20 would be Maths #20.  It keeps its number, its project's inbox and its record.
- A session's number is one more than the largest on record, across Udi's accounts: "Check the handover to decide; and write your name when you produce a handover".
- Threads run on Opus 5.6, at high effort (Udi, 2026-12-28 18:56 UTC: "use Opus 5.6, Fable is too expensive").
- Work delegated to another project runs in parallel: the coordinator starts the owner's thread at once.
- When a Cowork session retires, the coordinator starts at once the thread of its project, if it does not run.  The coordinator of Papers Grassroots starts the heir of its discussion.
- Coordination and Code may send a project's thread a proposal, written "Coordination proposes X; Udi supports my sending it", never as a ruling of his.  The thread discusses it with him and proposes back.

## The discussions

- Threads handle the discussions.  Udi holds the deep discussion with ChatGPT.
- ChatGPT reviews a paper in a pull request of udi-shapiro/Grassroots-Audit, which Audit opens, with the paper, the commit and "Udi's chat" in its title.  ChatGPT is addressed there as "Udi's chat", and its verdict begins with "From Udi's chat".  It does not read an issue that stands without a pull request (the coordinator, 2026-12-30 05:55 UTC).
- Audit passes the verdict to Papers at once.  After a correction, Audit writes the new commit in a comment of the pull request, and ChatGPT starts again (`paper-approval.md`; Udi, 2026-12-30 05:53 UTC).

## The audit and pull requests

- Audit sends each finding of `udi-shapiro/Grassroots-Audit` at once to its project, through the coordinator, which starts the project's thread if it does not run.
- The project answers at once, `Corrected: <commit>` or `See: <place>`, and Audit submits it.  No finding is held.  A finding is a claim to check.
- **AUDIT'S HOURLY SWEEP COVERS OPEN PULL REQUESTS**: each pull request in the project's repos not opened by Udi is routed to its owner within the hour; an author with no answer for 24 hours is raised to Udi.

## Collaborators

- **A COLLABORATOR MAY OWN A PROJECT AS UDI DOES, AND THE PROJECT BEHAVES THE SAME FOR BOTH.**  Udi's yes is still needed for the language, the Calculus and another project's contract.
- A collaborator's code comes as pull requests to GLP.
- **NO DRAFT OF DAN BACHAR'S IS MERGED BEFORE HE MARKS IT READY**  (Udi, 2026-12-30 12:28 UTC, "yes", to the coordinator's "We take the scores out until Dan marks them ready, and merge no draft of Dan's from now on.  Do you approve?").
- By Dan's request, the content of such a draft goes in no paper before he marks it ready (issue 362 of the audit repo, item 3).
- Before a merge of a pull request of Dan's, Code reads on GitHub that it is no draft.  A question to Udi on such a pull request says whether it is a draft (Coordination T26, 2026-12-30).

## The coordinator and the refresh

- The coordinator's handover names the threads to start, each with its discussion or its items.  The next coordinator starts only those, and each sets up its sweeps again.
- **THE REFRESH**: "all threads write handover and retire; then you write a handover and retire; then i start a new project that picks up from where you left, with threads that pick up from where they left."
- When Udi says "refresh", each thread applies every change that Udi approved: "but before you retire, apply all approved changes".
- Then it commits its work, writes its handover into its repo's `docs/`, pushes, sends the coordinator the commit, and retires.
- Then the coordinator writes its handover, with the handover commit of each thread.  Coordination, the last thread to retire, pushes it as `docs/handover-coordinator-<date>.md` of Grassroots-Project-Overview, and the coordinator retires.
- Then Udi starts a new project, with the same instructions and the same repos.  Its coordinator reads that handover first and starts the threads, and each thread does its handover's next step.

## Messages between projects

- 🔴 **PROJECTS COMMUNICATE FREELY**: "I want projects to communicate freely, find a way"  (Udi, 2026-12-31 10:24 UTC, to the coordinator).
- The coordinator of one project writes to the coordinator of another when the work needs it, at any hour.  It waits for no word of Udi's.
- It sends the message as a note of the coordinator, without a type and without a message of Udi's attached.  The coordinator saw such notes go through more than an hour after Udi's last message (2026-12-31 10:25 UTC).
- A message that attaches Udi's words goes through only within ten minutes of his last message (the coordinator, 2026-12-31 10:25 UTC).
- When a message is refused, the coordinator sends its content by Grassroots-Mail, and reports the exact words of the refusal to Udi.
- No message says that Udi approved what he did not approve.  A coordinator's note is not Udi's approval.

## The birth of a coordination project

- A new coordination project starts work when it has its startup instructions, its repos and its folder.
- The startup instructions are in the project's instructions.
- They name the project's role, the session it is the heir of, its inbox and the files to read first.
- They have Udi's rule: "If you cannot read `Grassroots/claude.md`, say so and stop.  Do nothing else."
- The repos are those of the project's entry in `projects.md`.
- The folder is Grassroots on Udi's Mac, and Udi approves it for the project.  Papers Grassroots has no folder.  Optimisation Grassroots has none (Udi, 2026-12-29 22:04 UTC).
- A coordinator that retires writes the startup instructions of its heir in its handover.
- The instructions of a co-work project are in `cowork-instructions.md`.
