# Code

A session reads this file before it writes or changes code, or says what a language or a program does.  Then it reads `GLP/CLAUDE.md`, which has every other GLP and Dart rule.  Before it codes an app it reads `contracts.md`.  The rules of a program shown in a paper are in `papers.md`.

## The paper is the source of truth

- **"YOU CANNOT CHANGE THE LANGUAGE OR ITS RUNTIME ENGINE WITHOUT MY APPROVAL."**  "Making the runtime comply with the spec does not need my approval; only runtime changes that go beyond the spec do."  This holds for every language of ours, its checker and its compiler.
- **ALL RULINGS ON CODE COME FROM PAPERS, NOT FROM UDI.**  "you cannot ask me for a ruling to write code that is not specified in a paper".
- **THE PAPER IS THE ONLY SOURCE OF TRUTH**: "implementation is NEVER the source of truth, only the paper is. And if there is a gap or an inconsistency between paper and implementation, this is a BLOCKER that must be fixed not bypassed or deferred."
- What the code does is never evidence of what a language or a platform is.  Read the paper, and run no experiment on the code to settle what the paper says: "there is formal syntax, either its accepts its formal syntax or there is a bug, which is a blocker. what is there to test?"
- An error in the paper found by coding is reported, and the coding stops.
- Implementation decisions go in the owning paper's Implementation Notes appendix.

## Ownership

- Ownership follows the layer, and `directories.py` names each directory's one owner.  Code owns what has no paper.
- A paper owns its implementation, with no spec/code split.  GLP-Spec is the authority on every language issue, and a construct enters the language only when a paper says why.
- Each language of the cascade has one paper, which owns the language, its checker and its compiler.
- What is written in a language is owned by the paper of the platform it specifies, in one copy.
- A test belongs to what it exercises, not to the language it is written in.
- Only its owner's thread and Code edit a paper's code; another thread sends Code the change it needs.
- The project Optimisation Grassroots tries changes only on branches `opt/…` of GLP.  It sends each try that succeeds to Coordination Grassroots as a suggestion, and the working code stays on main until the suggestion is taken (Udi, 2026-12-29 22:04 UTC: "have a separate project, similar to Lean in that it is a side project, that tries to optimise the implementation and then passes suggestion to you when it succeeds").
- sGLP is a separate language, compiled to GLP, and "should not impose any burden on GLP".

## Programs

- **ALL CODE IS WRITTEN IN GLP**: "I want all code to be written in GLP unless there is a reason not to, in which case explain it to me for my approval"  (Udi, 2026-12-29 21:45 UTC).  A session that needs another language sends its reason to the coordinator, for Udi, before it writes the code.  No old code is rewritten before his word on it (the coordinator, 2026-12-29 21:45 UTC).  Which code is not in GLP, and why, is in `docs/languages-2026-12-29.md` of Grassroots-Project-Overview.
- **EXISTING WORKING CODE IS NOT CONVERTED TO GLP NOW**: "let's not haste to convert existing working code to GLP; just write new code in GLP if possible, and add what is needed"  (Udi, 2026-12-29 22:04 UTC, on the table of languages).  A session whose new code needs something that GLP does not have says so to the coordinator, with its reason, and the coordinator asks Udi.
- A program that does not typecheck does not run.
- **NO NEW GLP CODE IS WRITTEN UNTYPED, OR WITH OPEN TYPES**, by hand or by a tool (`GLP/docs/typed-glp-manual.md` §18).
- A run of the cascade is recorded whole in `cascade/NAME/`; a simulation in `simulation/NAME/<date>/`.
- **STATE RECOVERY IS FUTURE WORK**: "NO! state recovery is subject of future work, we do not touch it here"  (Udi, 2026-12-31 13:47 UTC, in Papers Grassroots, on the save after each event and on the data that a phone lost, as Papers reports it).  So nobody writes code or text for a save after each event, or for a phone that lost its saved state.  The save and the restart that the paper on IGLP has today stay (Coordination T26, 2026-12-31).
- The commit gate is the green count with the known red set unchanged, quoted with its commit.
- Code prints the records once a day, when Udi goes to sleep.
