# How a paper is revised and approved

Udi asked for it on 2026-12-30 at 05:34 UTC: "I want each paper edited on their own branch, with confirmation cycles among Papers and Lean and your Code, and then chat, until all agree, and all changes presented to me and then I approve."

He approved this text at 05:53 UTC, in Papers Grassroots: "yes, but I want to discuss paper editing" (reported by the coordinator of Papers Grassroots).

His words on paper editing are in `papers.md`.

Where a rule of another file differs from this one, this one holds.

## Before the cycle

1. A change that alters what a contract means, or differs from Udi's word, goes to Udi first, as a question.
2. The cycle starts after his answer.
3. A change of meaning that comes up during the cycle also goes to Udi, and what rests on it waits.

## The branch

1. Each paper has one branch for its revision, in its repo.
2. The thread of the paper makes every change there.
3. The main branch keeps the text that Udi approved.
4. The code and the Lean proofs of the paper each have a branch that follows it.

## The cycle

Papers Grassroots runs the cycle of each paper, and shows the result to Udi.

1. The thread of the paper pushes a commit and names it to Lean and to Code, with the commits of the papers that it rests on.
2. The Calculus goes first.  A change in it opens again each paper that uses the changed part.
3. Lean checks the statements and the proofs of the paper at that commit.
4. Code checks that the contracts, the tool and the programs agree with the paper at that commit.
5. Each of them confirms the commit, or sends the fault with a proposed correction.
6. The thread of the paper corrects the text, and the cycle starts again at the new commit.
7. When Papers, Lean and Code confirm the same commit, ChatGPT reviews it.
8. A correction that follows ChatGPT's review goes through the cycle again.
9. The cycle ends when ChatGPT has checked the last commit and has no open finding.
10. If Papers, Lean and Code reject a finding, Udi gets it with the reason.  Such a finding is not open.

## The review of ChatGPT

1. Audit opens a pull request in the audit repo, with the paper, the commit and "Udi's chat" in its title.
2. The pull request starts ChatGPT.
3. ChatGPT writes its verdict there, beginning with "From Udi's chat".
4. Audit passes the verdict to Papers at once.
5. After a correction, Audit writes the new commit in a comment there, and ChatGPT starts again.
6. A pull request has one paper, or the Calculus and the digital paper together.
7. One ChatGPT session is responsible for each group: Calculus and digital; IVMAT; GLP, IGLP and TGLP; CSSN, Childhood and Villagers.  The central conversation has every other paper.
8. The responsible session may consult others, and only it publishes the verdict.
9. ChatGPT gives particular attention to Lean.  It compares the definitions, assumptions, quantifiers and conclusions with the paper, in both directions.  It looks for anything that Lean assumes and the paper claims to establish.
10. Audit accepts the verdict of the responsible session, also a closure that Audit cannot reproduce, and does not review again what that session closed.
11. The audit repo is the shared record of all sessions.

Items 6 to 11 are by ChatGPT's recommendation, sent by Papers Grassroots (allowed by Udi, 2026-12-30 06:22 UTC, reported by the coordinator).

## The approval

1. Udi gets all the changes of the paper together, against the main branch, in the order of the paper.
2. A first page lists the changes of meaning.
3. Each change is the full item, marked.
4. With them Udi gets the commit, and who confirmed it.
5. When a change in one paper requires a change in another, Udi gets both together.
6. Udi approves, or rejects items.
7. A rejected item goes back to the cycle, with every change that rests on it.
8. At Udi's approval the paper, its code and its proofs merge to their main branches together.
9. One exception: the new contracts wait on their branch, and go to GLP main together with the new compiler, also after the approval of the Calculus.  Until then the page /next of the site shows them.  (Udi, 2026-12-30 06:12 UTC, "yes", to the coordinator's question.)

## Udi's edits in Overleaf

1. Overleaf has the main branch of each paper.
2. Udi tells Papers when he edits there.
3. The thread of the paper merges each edit of Udi's into the branch at once.
4. Every session keeps the text of such an edit as Udi wrote it.

## The start

The marked items that wait for Udi now go to the branch of their paper, and Udi gets them after the cycle.
