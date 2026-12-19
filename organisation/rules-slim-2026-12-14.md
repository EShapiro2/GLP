# The slim set of rules, 2026-12-14: the cuts and the joins

Udi asked for it on 2026-12-14 (05:14 UTC: "the startup cost of a session is way too long.  I want to cut it drastically"; 05:18 UTC: "harmonise and cut drastically the text of the rules, some are redundant, some idiosyncratic, some necessarily verbose, some have unnecessary examples; i want a slim, terse, concise set of rules"; 05:19 UTC: "yes, but i don't want to read anything, do it well").  Coordination T22 wrote it.  Three helpers compared the old rules with the new, 558 rules in all, and what they found missing was put back.  The old rules are at GLP 7b4edf7d.  No session reads this file at its start.

## The files

- `claude.md` is the start file.  Until 2026-12-14 a session read `claude.md`, `writing-style-guide.md` and `claudese.md` at its start, 148 KB.
- `udi.md`, `papers.md`, `contracts.md`, `code.md`, `mail.md`, `sessions.md` and `repos.md` hold the rules that `claude.md` held, by the act they bind.
- `writing-style-guide.md` keeps its section numbers.  Its part "Talking to Udi" is in `udi.md` and `claude.md`.
- `claudese.md` and Section 41 of the style guide are unchanged.  The text check tests every text against them.

## Cut

1. The date and the source of each rule, the notes "restored 2026-11-28", and Udi's words that stood inside those notes.
2. "At a takeover the coordinator starts at once the Coordination, Code, Audit and Website threads": the later rule holds, that the next coordinator starts only the threads the handover names.
3. "A project's thread works on its paper and its contracts' text": the rule that a project's thread decides its project's content covers it.
4. "Report each step in one terse line as it completes; no silent work": the rule to write to Udi only when his response is needed holds.
5. Style guide, "Claude Code --- language only.  Code follows the language rules but not the length cap": the length cap binds every session.
6. Style guide, Section 9, a summary of Sections 1 to 8; the paragraph of Section 16 marked RETIRED; the second paragraph of Section 37, a record of the code as of 2026-10-20.
7. Style guide, Section 36: the earlier forms of a contract's title and box, and the sentence on the line order of `NAME.txt`.
8. Style guide: worked examples where the rule stands without them, and the lists of Sections 1 to 8 in short.
9. "an explicit ruling of Udi's", of a contract's name and owner: the rule says "Udi approves", since Udi approves and does not rule.

## Joined

1. The rules of asking Udi, from `claude.md` and from the style guide's "Talking to Udi", in `udi.md`: one question at a time with "several asks are numbered"; "ask nothing you can do yourself" with "never give Udi work"; "never append a caveat" with "state a requirement plainly".
2. The rules of discussion mode: "answer in one or two sentences" with "each side writes terse questions"; the two rules on what does not end a discussion.
3. "NEVER BYPASS A SOURCE" with "work only from the complete original".
4. The two rules on a blocker; the two rules on a deadline.
5. The rules of a session's name and of its start, three each.
6. The two rules on contract names.
7. The style guide's head, `claudese.md`'s four constructions and its entry on tenses, and Sections 17, 19, 20, 30 and 39, in the eleven lines of "My English" in `claude.md`.  The sections stay in the guide.
8. Style guide, Section 12: the three rules for definitions with the rule on `\temph`.  Sections 23 and 36: the order of a contract's box.

## New

1. A session reads one file at its start, and the file of an act before that act (Udi, 2026-12-14 05:16 to 05:19 UTC, to the coordinator's proposal).
2. A handover has at most 4 KB, and the coordinator's 8 KB (Coordination T22, 2026-12-14; Udi, 2026-12-19 18:25 UTC: "yes" to the marked item, claude.md, "Start, compaction and handover").
3. "A text that passes may still be Claudese": on 2026-12-13 Udi called Claudese a text that had passed the check (Grassroots-Project-Overview, `docs/handover-coordinator-2026-12-13.md`).

## Not resolved

1. Style guide, Section 35 forbids the `review` option of `acmart`, and Section 38 shows it in the short build.
2. `contracts.md` names Logic pragmas and Interface pragmas; the style guide's Section 36 names interface and implementation pragmas.
3. `GLP/CLAUDE.md`, Code's file, says that Clouds and helpers run on Opus; `sessions.md` says that threads run on Fable 5.2.
