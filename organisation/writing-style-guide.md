# Ehud Shapiro (Udi) - Writing Style Guide

A session reads this guide, to the heading of Section 41, before it writes or revises the text of a paper, or drafts a message that Udi will send.  It runs the text check on what it wrote, with `--paper FILE`.  My English is in `claude.md`, and the rules of talking to Udi are in `udi.md`.  The section numbers are fixed: other files cite them.  The text check tests every text against Section 41, and no session reads it.

Simple is beautiful.

NEVER hedge, gloss, soften, apologise, rhetorically repeat, add fluff, state negatively what can be said positively, or say indirectly what can be said directly.

NO flourish, NO ornate, NO rhetoric NO metaphors NO personification

**No rhetoric.**  State facts in their factual direction, with plain verbs.  Mathematical objects do not act: graphs, degrees, flows, numbers, and propositions never "decide", "supply", "answer", "tell", "reveal", or "capture" — write "solvency depends on the degrees", not "degrees decide solvency".  Fields, models, definitions, measures, and obligations do not act either: a field does not "ask", a literature does not "answer", an obligation does not "make precise".  No metaphors for technical content: holdings form a graph; they are not "read as" one.  No rhetorical scaffolding: "the tools of", "the language of", "the lens of", "as such questions are in X".  No contrast flourishes ("not X but Y") and no mirrored clauses ("separates what X does from what Y does"): state each side plainly.  No em-dash glosses of formal quantities ("---what it holds---"): name the quantity.  Write the verb: no elliptical apposition ("its value the issuer's credit").  If a sentence sounds better than the fact it states, rewrite it as the fact.

## A Message Udi Will Send

A message Udi sends in his name is his.  Write the fewest sentences that name what changed and why, and stop.  Two bullets, one or two sentences each, is the default for a set of changes.  The recipient has the paper; do not restate it.  If Udi has to say "shorter" or "plainer", the first draft was wrong.

## How a Paper Begins

- Title and abstract first; structure after.  A paper begins by agreeing what its claim is and what is novel about it.
- 🔴 **A new paper starts from an abstract as long as necessary and fully referenced.**  It states everything the paper will claim, with a citation on every claim that rests on prior work, and names every contender, requirement and result.  Writing starts once that abstract is agreed, and the paper is derived from it.  When the paper is complete, the abstract is shortened and its references removed.
- 🔴 **While a paper is under development, its abstract is the paper's specification.**  It states what the paper will claim, in the present tense, before the work behind a claim is done.  The abstract must be correct only upon submission, never before: a claim is not kept out of it, hedged, or put in the future tense because the demonstration, the proof or the code is not yet there.  "The abstract must match the body" (§10) is a condition on the submitted paper, and the work is brought up to the abstract, not the abstract down to the work.

## 1. Vocabulary

- Udi's words: "grassroots"; "decentralized control"; "permissionless", often with "serverless"; "third party", for a threat; "sovereign"; "accountability"; "egalitarian", against "plutocratic"; "verified provenance"; "surveillance capitalism".
- Never "adversary" or "attacker" for a threat, and never the vague "data harvesting".
- He avoids: marketing fragments ("no blockchain, no global state"); hyperbole ("revolutionary", "disruption", "game-changer", "paradigm shift"); a vague claim with no formal backing; "users" (write "people", "parties", "agents", "members"); "Web3", "trustless", dismissive terminology.
- "We", never "I".
- "Card" stays out of the body of a paper.  Udi's words: "the term "card" is so technical and obscure, even I dont understand it".  Write "Bob is asked to approve, and answers yes or no"; in a code fragment, a type named for what it asks, such as `Approval`.  The word may stand in an appendix that must use vGLP's definition.
- `\emph{...}` for a concept being introduced, not for mere emphasis; `\textbf{...}` for a key term in a numbered list; emphasis through parallel structure, with no exclamation marks.

## 2. Sentence Structure

- Short, direct statements mixed with longer explanatory sentences; a complex idea is broken into separate sentences.
- Foundation first: the principle, then its implications; observation, challenge, proposed solution, specification.  A paper concludes with broader implications or future work.
- His constructions: "Here we present..."; "Thus", "Hence", "Therefore"; "We note that..."; "One may conceive of..."; "Contrast this with...".
- A sentence follows from the one before it, and says so where the reader must know it: Hence, Thus, Therefore, since.  A row of facts with no reason between them is not an explanation.  (Udi, 2026-12-30 06:35 UTC, "yes", in Papers Grassroots)

## 3. How Definitions Are Introduced

- A formal definition is in a boxed environment, after an informal explanation in prose.
- Never assume that the reader knows a term.  Introduce a concept by contrast and by an example.

## 4. How Contrasts Are Drawn

- Acknowledge the alternative, describe it, then name its specific shortcoming: "While all these proposals aim to... they still require...".
- The tone is understated: technical limitations, grounded in the architecture, never moral failings.

## 5. Tone

- Neutral to slightly formal, authoritative; the reader is intelligent and uninformed.
- "We" for the paper.  The acknowledgement is the one place for "I", in a single-author paper.
- A rhetorical question is a tool for thinking.

## 6. How Claims Are Stated

- "Here we present...", then what it is and what it does; never "We propose a novel X that revolutionizes Y".  A claim is specific, bounded and placed against prior art.
- Novelty only with "To the best of our knowledge...".
- Hedges, when appropriate: "We informally claim..." where the proof is outside the scope; "may allow", "can support", "seems natural and sufficient".
- Assumptions are explicit, as design choices: "We assume that...".
- **NEVER describe in present tense things that are not true at present.**  If you are sure they will be true in the future, use "will".  If they may or may not be true in the future, use "may" or "can".  Write "will give regulators the freedom to ban..."; never "gives regulators the freedom to ban...".  Present tense is for what is demonstrated, proved, or done by existing systems.

## 7. Three-Part Structure

A complex concept is enumerated with (\ia), (\ib), (\ic), in parallel structure, each element with a brief description.

## 8. What He Does NOT Do

- **NEVER use the Arial font.**  If a sans-serif font is appropriate, use Calibri.
- No buzzwords, marketing, sentiment, aggressive tone toward competitors, hand-waving, over-simplification, informal abbreviations or rhetorical excess.
- **NEVER apologise.  Be factual.**  Phrases like "even though...", "although still...", "while not..." weaken claims by signalling a deficit.  State what is.
- **NEVER invent acronyms.**  Spell terms out each time, or use a pronoun.  Proper system names (GLP, FCP) and well-established short forms (LP) are fine.
- **NEVER do the minimal fix if it is not the correct one.  ALWAYS do the correct fix.**
- **NEVER introduce fluff.  ALWAYS remove fluff.**
- **NEVER use "the author" (singular).**  Always "the authors": the singular leaks single authorship in a double-blind submission.
- **NEVER use gloss.**  Do not follow a term or statement with a restatement of it in different words.  Either the term stands, or the term needs fixing.  One exception: the sentence after a hard definition, in Section 12.  (Udi, 2026-12-30 06:35 UTC, "yes", in Papers Grassroots)

## 9. Synthesis

Joined into Sections 1 to 8 on 2026-12-14.

## 10. How Abstracts Are Written

- Three parts: the world and its gap; "Here, we..." with the contributions; then, optionally, further results or the implementation.
- **Opening is about the world, not the paper.**  The first sentence never starts with "We" or "This paper."
- **The contribution claim ALWAYS begins with "Here,"**, followed by the verb: "Here, we present...".  In an abstract, never "In this paper, we...".
- **"We" throughout.**  Never "I", even for a single-author paper.
- **Contributions are specific and bounded**: what is defined, proved, shown or implemented.  When something is proved, say "we prove"; when shown, "we show".
- A general framework gets a concrete instance in the abstract ("befriending is guarded by both; unfriending is guarded by either").
- Several contributions use (\ia), (\ib), (\ic) or semicolons; no (a), (b), (c).
- **No citations**: refer to prior work descriptively.  **No Greek letters or symbolic parameters**: "supermajority threshold", not σ.  **No marketing**: no "novel" without justification; no "revolutionary", "groundbreaking" or "paradigm shift".
- **The abstract must match the body upon submission.**  This is the most important rule.
- Roughly 150–250 words.

## 11. How Contributions Are Written

- **State what was achieved**: write "A formal foundation for X"; the definition and the technique that give it are how.
- **The more detailed, the weaker.**  **Few items, not many.**  **No apologies or qualifications**: never "A first step toward a formal foundation".  Parallel structure.  **Match the abstract**: the same claims, in the same order, at the same level of generality.
- **No contributions paragraph in the introduction**: the abstract's contribution sentence carries them.
- **The introduction MUST use the abstract's language and SHOULD expand on it.**  It repeats the abstract; it does not revise it.
- In the introduction the contribution sentence may open with "In this paper,".
- **End the introduction with a paper-structure paragraph.**  It may give a sentence for each section.

## 12. Mathematical Text

- 🔴 **Theorems are one-liners.  All the machinery needed to make them so is stated and defined beforehand.**  The hypotheses are fixed in a sentence before the theorem, and every notion it needs is a definition.
- **"1. NO VERBIAGE  2. NO UNNECESSARY FORMAL SYMBOLISM  Clean, simple, clear, My English definitions that are precise and formal without being formalistic."**  A symbol that only the proofs use is introduced in the proofs.
- **A definition first names the larger class, then the condition**: "Something of a certain class [that has both x's and non x's] is x if [certain conditions hold of x].  So, first define (or borrow from previous definitions) the larger class or type that includes both x's and non x's, and then define among them the x's based on the conditions that they satisfy within that class."  Never "an x is so and so".  A condition that is already a defined kind goes into the kind: "A proper ground instance a of an implication of G is an act of G".  Name the notation in the same sentence, with no "We write".
- 🔴 **A formal definition is for mathematical content, and it is short.**  "Definitions cannot be that long"; "Formal definitions are needed for defining mathematical content used in proofs etc.  Precise descriptions can be made without wrapping them in formal definitions.  Compilation can just be described."  A program, a compilation, an implementation or a procedure is described precisely in text, never as a formal definition or a run of consecutive definitions.  A long mathematical definition is broken into several, or its parts are made precise in text outside it.
- 🔴 **NEVER use the LaTeX definition environment for something that is not math, but is prose.**  Define such a term informally, with `\emph`, in running text.
- 🔴 **NEVER include explanatory text in mathematical text: definitions, theorems, proofs.**  It goes before or after the environment.
- 🔴 **Mathematical text never forward-references a definition.**  Move the earlier-needed material earlier; no "(defined below)" and no forward `\ref`.
- 🔴 A term is marked `\temph` once, in the definition that defines it; a definition that uses a term defined elsewhere writes it plain.  Use `\temph` only for defined terms inside definitions; everywhere else, use `\emph`.
- 🔴 A definition states what the thing is and nothing else: no repetition, no explanation, no consequence.
- A definition has about 60 words, a formula counted as one word.  It defines one notion, or a few that belong together, as "Oblivious, Interactive, Grassroots".  A definition of more than 140 words is broken into several, unless it lists the transactions of one transition system.  (Udi, 2026-12-30 06:35 UTC, "yes", in Papers Grassroots)
- Before a definition or a theorem, one sentence says why the paper needs it, as "To define the notion formally we employ the notion of projection."  (Udi, 2026-12-30 06:35 UTC, "yes", in Papers Grassroots)
- If one line says what the paper proves, that line is the theorem.  The steps of its proof are lemmas, and its cases are corollaries.  (Udi, 2026-12-30 06:35 UTC, "yes", in Papers Grassroots)
- After a hard definition, one sentence outside its box may say it in words, as Udi's "Namely, a federation graph is fully-defined by its members' subgraphs."  (Udi, 2026-12-30 06:35 UTC, "yes", in Papers Grassroots)

## 13. Mathematical Self-Containment

Every definition, theorem, lemma or proposition that a paper's results depend on is in the paper, in the body or in an appendix.  **Citation does not replace inclusion.**  A result that is not novel is included formally and cited: "we recall the following from [Smith and Jones 2020]".  A specialisation of a general notion is stated formally, with the general source cited.  Definitions that the paper depends on and does not contribute fit in an appendix; those it builds on directly are in the body.

## 14. Citations

Cite generously and inclusively: every originator of a concept, and contemporaneous work.  Do not omit a citation to reduce clutter, and do not single out one author when several deserve credit.  Cite a concept the same way each time.

## 15. Proofs

Proofs are either complete or absent.  A complete proof is in the body or in a Proofs appendix, with `\begin{restatable}` in the body and `\restatestmt{...}` in the appendix.  **No proof sketches**: no "Proof (sketch)", no "It can be shown that...", no "the proof proceeds by induction on $k$".  A proof that is in a prior paper is cited, `\begin{theorem}[\cite{author2024}]`, never paraphrased.

## 16. LaTeX Source Conventions

- 🔴 **A paragraph is one line of source, IN EVERY TEXT YOU WRITE.**  NEVER break a line inside a paragraph.  This holds of LaTeX, Markdown, notes, inbox entries, handovers and comment blocks.  A hard-wrapped paragraph is re-flowed when its file is next edited, which needs no approval.
- **Never show Udi LaTeX in a conversation** (`udi.md`).
- **Tie a citation to the text before it: `text~\cite{key}`.**
- 🔴 **NEVER comment on, flag, or surface extra or inconsistent whitespace in LaTeX source.**  The sole exception is whitespace inside `verbatim`, where it renders.  Fix them silently when you are already editing the line; NEVER bother Udi with them --- his time is precious.
- **Never introduce PDF document metadata in the LaTeX preamble**: no `pdftitle`, `pdfauthor`, or other `\hypersetup{...}` entry that sets a document property.  If a template includes these, remove them.

## 17. Write Directly, Not Defensively

- A hedge invites the objection it deflects: *"a possible…"*, *"one such…"*, *"for instance"*, *"if desired"*, *"perhaps"*.  Write the indefinite article and a flat verb: *"CGMS provides a decision rule"*, not *"CGMS provides one such decision rule, for instance"*.
- Emphasis that insists on what the sentence already says plants the doubt: *"and no others"*, *"the whole reason"*, *"the sole rationale"*, *"entirely"*, *"whatsoever"*, *"at all"*, *"of any kind"*.  **Cut the insistence.**  Where completeness is a claim, state it in a sentence that can be checked.
- 🔴 **NEVER add a statement that something does not exist, after you state explicitly what exists.**  This governs the bullet above: a second sentence asserting completeness, after a universal statement, is the same insistence at greater length.

## 18. Prose Must Not Restate a Table

Prose beside a table, a list or a figure adds only the reason behind an entry or a consequence of it.  **State each fact once, where it belongs best.**

## 19. Predicate, Do Not Perform

State claims with plain verbs: *"X requires Y"*, *"X is restored by Y"*.  Cut verbs chosen for drama: *"admits"*, *"demands"*, *"diverges"*, *"is healed"*, *"reintroduces"*.

## 20. State It Plainly, Once

- **One claim per sentence.**  A hard limit gets a short sentence, stated flatly.
- **State a capability or limit; do not justify it in place.**
- **Define by the essential property**, never by a boundary and its consequence, as "a prefix ending before the compromise, abandoning the fraudulent suffix".
- **Plain agent nouns**: "thief", "victim", "the person"; never "an attacker holding the key".
- **Plain verbs**: is, has, can, may, gives, holds, records, restores, recovers, proves, shows.
- **Cut connective filler**: "Against this,", "That said,", "It is worth noting,", "Notably,", "Crucially,".  "However" and "Thus" stand where they carry a real contrast or consequence.
- **No trailing clause.**  A complete statement ends where it ends.  Cut at the comma: "an atom is a syntactic object with no truth value, *which a state holds or does not*".

## 21. Offering Revised Text

- **What Udi deleted stays deleted.**  Restoring it takes his express consent naming the text.
- **Anchor on Udi's own words.**  Where he gave the wording, rebuild the sentence from his words.  Normalise only typos, and flag them.
- **One concept, not two.**  Do not split a claim into named notions when one answers the question.
- **State a named condition once.**  Do not gloss a condition with a paraphrase of itself in the same sentence: "under eventual synchrony" and "after the network stabilises" are one condition stated twice.
- **Quantifier scope is a truth claim.**  "eventually every X" is not "every X"; "may" is not "does".
- **Use the paper's existing vocabulary**: "friends", not the graph-theoretic "endpoints".

## 22. Foreign Terms and Borrowed Machinery

- **Never use a term of another field without defining it in plain words.**  If the definition costs more than the point deserves, make the point without the term.  Test: an intelligent reader outside the field must not need to ask "what is X?" for any word in the sentence.
- **State the fact**, what the mechanism does, as "The protocol records provenance"; never its frame, as "transfer by endorsement and delivery, presentment, and protest".
- **Do not import another field's problem inventory.**  Mention only what the paper needs.
- **One notion per sentence, plainly ordered.**

## 23. Legal Text

🔴 **Law is like mathematics: NEVER include explanatory text inside a contract, a clause, or any other legal instrument.**  A clause states an obligation, a permission or a prohibition, and nothing else.  **A contract is self-contained**: its box holds every definition that is part of it.  A definition outside the box is a formal definition, which the box cites explicitly.  Section 36 has the order of the box.

## 24. A Revision Never Mentions the Earlier Version

🔴 **When editing or revising a paper, NEVER refer to the earlier version or explain how the new one differs.**  No "previously", "in the earlier version", "we now", "what was X is now Y", "this replaces"; no remark, footnote or comment recording what changed.  Git and arXiv hold the change.  This governs the paper's own earlier drafts: prior published work is cited as usual, and the rule files and the records do say what they used to say.

## 25. Do Not Use a Term Before It Is Defined

🔴 **Avoid using technical terms that are defined only later, providing a forward reference to the explanation/definition.**  Instead, use a more abstract description that avoids the technical term, and, if needed, provide a forward reference to the details.

## 26. Citation Numbers Are Sorted and Compressed

🔴 **Every paper loads a package that sorts the numbers inside a citation and compresses runs of three or more**: `[36--38,41]`.  With `llncs.cls` and `splncs04.bst`: `\usepackage[nospace]{cite}`, before `hyperref`.  With a natbib-compatible style: `\usepackage[numbers,sort&compress]{natbib}`, before `hyperref`.  The reference list keeps the order of its `.bst`.

## 27. Fitting a Page Limit: Vertical Space Before Text

🔴 **When a paper is over its page limit, take the vertical space first and cut text only once the space is gone.**  NEVER change the class's fonts, margins or heading typefaces.  Compile and read the page of the References heading; never judge by eye.  In order of yield, as measured on SPM's camera-ready with `llncs`:

1. The class's theorem spacing: re-issue `\@spthm` and `\@Thm` with `\topsep 2pt`, their bodies copied verbatim.  `\thm@space@setup` does nothing here: `llncs` theorems come from `\spnewtheorem`.
2. `\smallskipamount`, `\medskipamount`, `\bigskipamount`.
3. The skips of `\section`, `\subsection`, `\subsubsection` and `\paragraph`, the font argument copied verbatim.
4. Display skips, through `\g@addto@macro\normalsize`.
5. `\setlist{nosep}` (enumitem).
6. `\textfloatsep`, `\floatsep`, `\intextsep`, `\abovecaptionskip`, `\belowcaptionskip`.
7. `\raggedbottom`.
8. `\usepackage[expansion=false]{microtype}`.  Plain `microtype` fails on LNCS's Type 1 fonts.
9. `\looseness=-1` at a long paragraph whose last line is short.

## 28. A Person Is "They"

🔴 **A person is not "it", it is "they".**  A person, natural or legal, takes "they", "their", "them", and "who".  "It" is for a coin, a bond, a ledger, and an institution named as such.  🔴 **Alice is "she" and Bob is "he"**: "A person takes the pronoun they; for readability we may write she for Alice and he for Bob etc."  This holds in the prose and in the clauses of a box; every paper and contract follows when next edited.

## 29. An Abstraction Is Never Made More Concrete for the Convenience of the One Below

🔴 **An abstraction is never made more concrete for the convenience of the abstraction below.**  A layer of the cascade is specified at its level, in its terms; the theorem between two layers states what is implemented and how.

## 30. Write Every Explanation as If Explaining It to Udi

🔴 **When you add explanatory text to a paper, imagine you are explaining it to Udi.**  🔴 **The chat sentence is the standard, and it goes in the paper.**  "Why don't you use this clear language in the paper, only with me?  think of me as the reader"; "just use the text you used to explain me, so it is clear".  Where the explanation needs a paragraph before the point, the point is not yet clear enough to write.

## 31. Repair With What the Sentence Already Has

- 🔴 **A correction that costs readability is not a correction.**
- 🔴 **Precision belongs in the citation, not in the sentence.**  A sentence built of terms of art: "Nobody can read this.  I keep mine."  Write "legally-binding also in electronic form", and cite.
- 🔴 **Repair with the smallest word the sentence already permits**: "and have yet to be similarly measured".  Keep the sentence count.

## 32. A Grant Proposal Proposes What We Already Know How to Do

🔴 **A grant proposal says we will do what we already know how to do, or have already begun without publishing.**  Unpublished work is written as the plan, in the future tense, and not listed as a preliminary result.

## 33. Related Work in the Body Cites Every Reference

🔴 **"related work in the body must include ALL references; text can be terse and expanded in appendix"**.

## 34. Answering a Comment in the Paper

🔴 **A comment is answered by the paper, never by an explanation.**  Every comment a person leaves in the source gets a reply, `\udi{...}`, right after it, in one of three forms:
- `Corrected: <where>.` --- the text was wrong or unclear, and is fixed;
- `See <where>.` --- the text answers the comment, as it stood or as revised; where the comment does not hold, that text says why;
- `Removed.` --- the text the comment is on is cut.

Only the commenter deletes a comment, and the replies with it.  Never delete, comment out or hide another person's comment; never edit a reply already in a thread, add another at the end; and when deleting text that carries a live comment, keep the comment where the text was.

## 35. No Line Numbers in a Submission

🔴 "remove line numbers unless explicitly asked for": **a submitted paper carries no line numbers unless the venue asks for them.**  No `review` option of `acmart` and no `lineno`.

## 36. A Contract in a Paper

- 🔴 **The term is grassroots contract, not grassroots social contract.**  The genus stays in the definition: "grassroots contracts are social contracts meeting Proudhon's six conditions and two more".  Every paper takes the term, the box and the names of this section when next edited.
- 🔴 **Each contract a paper quotes goes in a box of its own, like a mathematical definition**: "Only the bare formal/legal text; any explanations or prose --- outside the box, before or after".
- The box is `contractbox` of Coordination's `main.tex`: a boxed title on the top-left edge, a rounded 1pt frame, a light grey background.  The title is the contract's name, one plain word or two, as `Friendship` and `Community Bank` (`GLP/calculus/NAMES.txt`).  A borrowed contract names its owner on the title; the owner is the `% Owner` line of its `<NAME>.txt`.
- The box holds, in this order and nothing else: the relation line; the definitions that are part of the contract; the declaration of its names, `Alice, Bob and Carol are persons.` ("i want the people names last, before contract text"), which defines what the clauses use; the clauses, numbered from 1.
- 🔴 **What a contract extends is the first line of its box, alone, ending with a reference to the paper of the contract it extends**: "GDO extends GSG~\cite{...}."  The relation is one that the Calculus defines, with its verb, never "replaces" or "extends with changes".  A paper not on arXiv is referenced by "acronym and title, and then ", in preparation"", as "GDO-L extends GDO (GRH, Grassroots Ride-Hailing, in preparation)".  A contract of the same paper takes no reference.
- 🔴 **Each clause opens with the symbol of its legal modality, by GSC's macros**: `\enf`, `\att` and `\und`, which GSC's `main.tex` defines, after the clause's number and before its title, `\item \enf~\emph{Acquaintance.}`; never `$\blacksquare$`.  The model is GSC's `sections/02-contracts.tex`.
- 🔴 **A contract has two levels of emphasis: the clause's title in bold italics, and the name of each of its acts in bold**, the rest of the clause plain, wherever a contract is shown: in a paper's box, on the site and in the app.
- 🔴 **Pragmas are of two kinds, interface and implementation, and the heading names the kind**: `\pragmas{Interface}`, `\pragmas{Implementation}`, and `\pragmas{}` (GSA's `main_SGSG.tex`).
- The prose cites a clause as `Friendship:1`.  The text in the box is the repo's copy, `GLP/programs/<dir>/<NAME>.txt`.

## 37. A Screenshot in a Paper

🔴 **Every paper with screens carries this note, Udi's text**: "This is a screenshot of the XXX mini-app, compiled from the XXX social contract down the abstraction cascade. One instance of the app on an iPhone simulator runs the mini-app of every agent; the agents communicate over channels within it, and the screenshot shows one person's screen."  XXX is the app and its contract.  The note ends: "All source code and all artefacts, including the social contracts and the artefacts the abstraction cascade produces from them, are in the public repository \repo."  Code tells Coordination when a fact of the note changes.

## 38. The Full Version and the Short Version

🔴 **One source, two builds**: "I dont want to manage two; same format, just not anonymous, and full".  The full version is complete and not anonymous, for arXiv; the short version is the submission, anonymous where the venue is double-blind, within the venue's limits.  Both have the venue's class and options, the short with the anonymous and review options: `\documentclass[sigconf,anonymous,review]{acmart}` and `\documentclass[sigconf,nonacm]{acmart}`.  The full version is never a different class or layout.

- At the top of the main file, before `\documentclass`: `\newif\iffull`, with `\fulltrue` or `\fullfalse` the one switch; `\newcommand{\full}[2]{\iffull#1\else#2\fi}`, the full text first; `\newif\ifanon`, set by `\iffull\anonfalse\else\anontrue\fi`; `\repo`, the anonymised repo under `\ifanon` and GitHub otherwise.
- Text only in the full version is under `\iffull ... \fi`; only in the short, under `\iffull\else ... \fi`.
- The full version's title carries " (Full Version)", through `\full{ (Full Version)}{}`.
- Both versions are built and their page counts checked before every push.

## 39. Tense: Past, Eternal, Future

🔴 **Work done is written in the past, an eternal principle in the present, and work to come in the future.**  "work done in the past belongs to the past, eternal principles should be stated as such, and future work is in the future.  nothing happens at the present, except the passing of time."  What we did, and what a cited paper did, is past.  "The protocol is safe" is present; "we proved it safe" is past.  "Here, we present ..." stands.

## 40. Speech-Act Schemas in a Paper

🔴 **A paper shows speech-act schemas as its examples, and not VMAT transactions, unless the paper is specifically about VMAT.**  The model is the box "GD: Speech-Act Schemas" of SRC's `sections/sybil-resilience.tex`, with its macros `\sashead` and `\sasbody`.

1. One `contractbox`, titled `<NAME>: Speech-Act Schemas`.
2. The schemas are numbered by the clauses of the contract, the number and nothing else: no symbol of its legal modality, no clause title and no schema name.  A clause with two schemas has both under its number.
3. A schema is mathematics in the paper's font, not code: atoms in math italic, the negation sign, and the math left arrow, not GLP's `:-`.
4. The head is flush left after the number, then the arrow.  The body starts on a new line, indented, filled to the width, and continues on further lines at the same indentation; it ends with "guarded by", the guards and a full stop.  Every head starts at the same indentation.
5. The undertaking formula of an undertaken clause is under its number in the same layout: the condition and the leads-to arrow on the head line, the response on the body line, ending with "undertaken by" and the obligor.

## 41. Wrong and Right

Each text Udi could not read, or had to ask to have in his English, is entered here as the wrong text and the right text (Udi, 2026-11-20, "yes" to the coordinator's proposal: a tool of Code's tests every text against this section, `claudese.md` and the rest of this guide before Udi sees it; every thread runs it on each message to Udi and each contract clause, and rewrites what fails; Coordination adds each failure Udi points out here).  The form is fixed so that the tool can read it: one entry per block, its lines beginning `Wrong:`, `Right:`, `Why:` and `Source:`, in that order, each on one line, a blank line between entries; an entry is made only with a right text that is Udi's own or one he accepted.

Wrong: when Orga presented a Carol-coin to her and she redeemed it neither by a coin nor by a Dollar
Right: if she fails to redeem a Carol-coin Orga holds
Why: a story of events where a condition is meant; say the condition, in the fewest words.
Source: Udi, 2026-11-20, Currencies' clause 5.

Wrong: We cited it because its demand is ours: test the deployed specification, with no surrogate.
Right: We cited it because its requirement is ours: test the deployed specification, with no surrogate.
Why: in My English demands come from a person; a specification has requirements.
Source: Udi, 2026-11-22 16:45 UTC.

Wrong: Any other distribution changes only the draw of an activation time, and not the language (Section 7).
Right: Supporting another distribution only requires changing how an activation time is drawn.
Why: a distribution as the actor, a noun for the act, and a negative tail after the statement; say what supporting it requires.
Source: Udi, 2026-11-22 16:55 and 16:58 UTC, the sGLP rebuttal.

Wrong: Supporting another distribution requires changing only how an activation time is drawn; the language does not change (Section 7).
Right: Supporting another distribution only requires changing how an activation time is drawn.
Why: a negative tail restating what "only" already says; delete it.
Source: Udi, 2026-11-22 16:55 and 16:58 UTC, the sGLP rebuttal.

Wrong: A yes to a text in chat is not his consent to replace his words in the paper.  A change to his sentence is shown to him as his sentence, marked.  At his yes the paper gets his sentence with that change and nothing else.
Right: A change to his text is made only as he approved it, marked.
Why: "too wordy and in Claudese, try to say it in one short sentnece"; a rule told by what is not consent, and as a story of steps.
Source: Udi, 2026-11-22 23:21 UTC.

Wrong: N(C) := {v : v is a variable of C, and an agent occurs in a term of its type}
Right: A variable of a type that includes an agent is an agent variable.
Why: a symbol for a notion that a plain term names; the proofs use the symbol, the definition does not need it.
Source: Udi, 2026-11-27 21:58 and 22:18 UTC, the Calculus, Section 5, reported by the vGLP Cowork session.

Wrong: Provenance.  For every clause C of G, each variable of N(C) that occurs in a literal of H+ is in A(C) or occurs in a literal of B+.
Right: Agent provenance.  An agent variable in a head atom occurs as an agent of the clause or in a primitive body atom.
Why: four symbols for what plain words say; and the condition is named for what it is of.
Source: Udi, 2026-11-27 22:01 and 22:09 UTC, the Calculus, reported by the vGLP Cowork session.

Wrong: Gamma(C) := (A(C), {{u, v} in A(C) : u differs from v, u:s in B+, v in ag(s)})
Right: The graph of a clause has its agents as vertices, with an edge between u and v if v occurs in a primitive body atom of u.
Why: a set formula for a graph that one sentence describes.
Source: Udi, 2026-11-27 22:23 UTC, the Calculus, Section 5, reported by the vGLP Cowork session.

Wrong: Volition.  For every clause C of G, Gamma(C) is connected or each of its connected components has a member of Q.
Right: Volition.  A clause whose graph is not connected has a guard in each of its connected components.
Why: the disjunction did not say which clauses need guards; "So say it".
Source: Udi, 2026-11-27 22:21 UTC, the Calculus, reported by the vGLP Cowork session.

Wrong: A clause I = H <- x:person, y:person guarded by x, y of a grassroots contract G, with x differing from y and A(I) = {x, y}, is an introductory act of G if: 1. H = H+, and H has literals x:s and y:s' with y in ag(s) and x in ag(s').
Right: A clause I of a grassroots contract G is an introductory act of G if: 1. Its agents are x and y, both are its guards, and its body is x:person, y:person.  2. Its head has only atoms, with y in a head atom of x and x in a head atom of y.
Why: the form of the clause written as a formula and its head by set equations, for what two plain sentences say.
Source: Udi, 2026-11-27 22:23 UTC, the Calculus, reported by the vGLP Cowork session.

Wrong: A positive atom is a literal that is not negated.
Right: An atom, a negated atom; a literal is an atom or a negated atom.
Why: "An atom is always positive, no need to say.  A negated atom is what it is. A literal is an atom or a negated atom."
Source: Udi, 2026-11-27 22:07 UTC, reported by the vGLP Cowork session.

Wrong: A clause agent is an agent of the clause.
Right: (the sentence is deleted)
Why: "huh? a rose is a rose is a rose?": a definition that says nothing.
Source: Udi, 2026-11-27 22:07 UTC, reported by the vGLP Cowork session.

Wrong: That definition has no notion of agents that are not persons; since the Calculus introduces them, it defines grassroots for persons only.
Right: A grassroots protocol is oblivious, and any two sets of its persons that have not interacted can always come to interact.
Why: "Since you are recalling Calculus, no need for this at all.": a paper that recalls a definition recalls it, with no account of its history.
Source: Udi, 2026-11-27 21:53 UTC, Compiling GC, Section 3, reported by the vGLP Cowork session.

Wrong: Suppose that from some configuration on no attempt of a class [t] is decided, while in every configuration some act of [t] holds with all its guards for [t].
Right: Let a class [t] meet the hypothesis of steadiness (Definition Steady) in a suffix of r'.
Why: a supposition that restates a definition's hypothesis at length; name the definition.
Source: Udi, 2026-11-27 14:08 UTC, to vGLP #27: "Claudese, note it and try again"; the right text, 14:14 UTC, "yes"; reported by vGLP #27.

Wrong: If the answer is yes, the question waits only while a question with priority over α, answered yes, is pending at q, or while q is blocked, and both end as for the start.
Right: If q answers yes, its question waits while q has a question with priority over α answered yes pending, or q is blocked.  Such a question belongs to an attempt that is not stuck, so it closes at q.  An attempt that blocks q closes at q, as shown above, and q becomes blocked again only finitely often.
Why: two conditions and a conclusion by analogy in one sentence; say each fact, and why it holds, in its own sentence.
Source: Udi, 2026-11-27 14:20 and 14:22 UTC, to vGLP #27, reported by vGLP #27.  Two phrases of the right text are changed by claudese.md 46 and 47 (Udi, 2026-12-30 06:35 UTC, "yes").

Wrong: Both end, as they do for the start.
Right: Such a question belongs to an attempt that is not stuck, so it closes at q.  An attempt that blocks q closes at q, as shown above, and q becomes blocked again only finitely often.
Why: "as they do for X" points at an analogy in place of the fact; state the fact and its reason.
Source: Udi, 2026-11-27 14:21 and 14:22 UTC, to vGLP #27, reported by vGLP #27.  Two phrases of the right text are changed by claudese.md 46 and 47 (Udi, 2026-12-30 06:35 UTC, "yes").

Wrong: with H' and B' sets of well-typed literals and Q' a set of agents of its literals, any of the three empty.
Right: with H' and B' sets of well-typed literals and Q' a set of agents of its literals; any of the three may be empty.
Why: "present tense is Claudese!  any of the three may be empty.  record this for the future".
Source: Udi, 2026-11-25 23:32 UTC, to Calculus #10, reported by the Calculus Cowork session.

Wrong: Issue: an act inherited along two lines becomes two acts, and the weaker one is a route; 40 contracts change.
Right: Issue: an act inherited along two lines becomes two acts, and the act may then be taken under the conditions of one line alone; 40 contracts change.
Why: "and the weaker one is a route; - my english?": "is a route" for "may be taken".
Source: Udi, 2026-11-26 16:56 UTC, to Calculus #10, reported by the Calculus Cowork session.

Wrong: Solution: the Logic pragmas say them with what the logic has, votes and a clause for each agent; no math and no text changes.
Right: We write the Logic pragmas of Guardians again, and the logic stays as it is.
Why: "Claudese, try again": a text as the actor of "say", and "what the logic has" names nothing.
Source: Udi, 2026-11-26 17:50 UTC, to Calculus #10, reported by the Calculus Cowork session.

Wrong: An act inherited along two lines is one act, with what both lines added to it.  For example, Warded Groups has Person unfriend of Friendship:2 from Groups and from Guardians, with what each of them added.  Two acts that differ in more are two acts: Rehearsal Rooms has Retire of an organisation and Retire of a ward.
Right: An act of a contract that two of these contracts inherit from is added once, with the conditions, the consents and the effects that either of them added to it.
Why: "is this math or verbiage?": the rule told in loose words, "along two lines", "what each added", "differ in more", with an example in place of the rule.
Source: Udi, 2026-11-26 20:48 UTC, to Calculus #10, reported by the Calculus Cowork session (Calculus record item 117).

Wrong: Two of these contracts may have one act of a contract they both inherit from, each with what it added to the act.  If the two acts differ only in what was added, they are added as one act, with what both added; otherwise both are added.
Right: An act of a contract that two of these contracts inherit from is added once, with the conditions, the consents and the effects that either of them added to it.
Why: "this is Claudese, try agaiun": a clause with no verb, "each with what it added", and a rule split in two cases with "otherwise".
Source: Udi, 2026-11-26 20:42 UTC, to Calculus #10, reported by the Calculus Cowork session.

Wrong: Two acts of these contracts that are one act of a contract they both inherit from, each with conditions, consents and effects added, are added as one act, with the additions of both.
Right: An act of a contract that two of these contracts inherit from is added once, with the conditions, the consents and the effects that either of them added to it.
Why: "much better! now this is still Claudese, can you try in my english?": a clause with no verb, "each with ... added", and a noun made from a verb, "the additions of both".
Source: Udi, 2026-11-26 20:46 and 20:48 UTC, to Calculus #10, reported by the Calculus Cowork session.

Wrong: Q: Shall I bring the sentence on madGLP fully to IGLP: the conditions of its two theorems, and the smartphone implementation as still in development?
Right: Q: Shall VMAT say of madGLP what IGLP says?
Why: "this is Claudese, don't you have a Claudese filter? speak my english": "bring X to Y" for making a text say what another paper says, and a question that lists the mechanics of a change after a colon.
Source: Udi, 2026-11-26 22:06 UTC, to VMAT #4, reported by the VMAT Cowork session.

Wrong: An act of G is a proper ground instance a of an implication of G (Definition Ground instance, participants), with participants A(a) and guards Q(a); a is unguarded if Q(a)=∅, and guarded otherwise.
Right: A proper ground instance a of an implication of G (Definition Ground instance, participants) is an act of G, with A(a) its participants, Q(a) its guards, a unguarded if Q(a) is empty, guarded otherwise.
Why: a definition says "an x is so and so"; name the larger class first, then the condition that makes x.
Source: Udi, 2026-11-28 14:53 and 15:18 UTC, to vGLP #30, Compiling GC, Definition Act: "record the before and after as example and guideline of how I would like all math text revised and cleaned".

Wrong: A ground instance a of an implication of G is an act of G if it is proper.
Right: A proper ground instance a of an implication of G is an act of G.
Why: a condition that is already a defined kind goes into the kind.
Source: Udi, 2026-11-28 15:06 UTC, to vGLP #30: "why not: A proper ground instance a of an implication of G is an act of G".

Wrong: A proper ground instance of an implication of G is an act of G.  We write A(a) for the participants of an act a, and Q(a) for its guards.
Right: A proper ground instance a of an implication of G is an act of G, with A(a) its participants, Q(a) its guards.
Why: a second sentence to introduce notation the first can carry.
Source: Udi, 2026-11-28 15:16 UTC, to vGLP #30: "why cumbersome? I like simple and elegant!".

Wrong: Each operation of Definition 15 gives a grassroots contract.
Right: Each operation of Definition 15 applied to grassroots contracts produces a grassroots contract.
Why: "gives" of an operation; an operation is applied to a thing and produces a thing.
Source: Udi, 2026-11-28 16:12 UTC, to Calculus #13: "huh?", and "note that gives is Claudese".

Wrong: which requires x and y are friends
Right: which requires that x and y are friends
Why: "requires" with a clause needs "that".
Source: Udi, 2026-11-28 16:04 UTC, to Calculus #13: "can you speak English?".

Wrong: Join: Alice and Bob may jointly Bob is a member of the group Grupo of Alice and Alice has Bob as a member of the group Grupo, provided Alice is the leader of Grupo, Alice counts Bob as a friend, Bob counts Alice as a friend and not Bob is a member of the group Grupo of anyone.
Right: Join: Alice may add Bob to Grupo, with the consent of Bob, provided Alice is the leader of Grupo, Alice and Bob are friends, and Bob is not a member of Grupo.
Why: "expansion is terrible english"; a schema shown to a reader keeps its defined phrases and its act phrases.
Source: Udi, 2026-11-29 15:29 and 15:30 UTC, to vGLP #33: "New English is fine, record it and make sure it is used and not the previous bad English."

Wrong: A name in an act or in a citation of T has the type that the names line of T declares for the name. A name that the names line of T does not declare has the type that the name has in the first of T_1, ..., T_k that has the name. A name in an act of the full text of T_i has the same type in the full text of T.
Right: A name w in T has the type that the names line of T declares for w, or else the type of w in the first of T_1, ..., T_k that has w. A name in an act of T_i keeps its type in the full text of T.
Why: a thing named again and again in a sentence has a variable.
Source: Udi, 2026-12-26 15:52 UTC, to Maths #46: "this does not fit human consumption, maybe use variables names for the names, rather than saying name 20 times in a sentence"; reported by Maths #46, mail of 2026-12-26 15:57 UTC.

Wrong: No agent of B is given to y only by a functional computable atom.
Right: Each agent that the conditions of an act name is a participant of the act, or is named by a condition on the guard.
Why: what is excluded in place of what holds; letters, B and y, for things that have plain names, the conditions of the act and the guard; and "is given to", with no one named who gives.
Source: Udi, 2026-12-28 18:11, 18:12 and 18:15 UTC, to Distributed #16: "why? issue and proposed solution?"; "OK, try to state it positivelyt"; "finally!"; reported by Distributed #16, mail of 2026-12-28 18:16 UTC.

Wrong: Each agent of an atom of B that is not an agent of C occurs in a primitive atom of B_y.
Right: Each agent that the conditions of an act name is a participant of the act, or is named by a condition on the guard.
Why: letters, B, C and B_y, for things that have plain names; and an exception inside the subject, "that is not an agent of C", where the two cases stand side by side.
Source: Udi, 2026-12-28 18:14 and 18:15 UTC, to Distributed #16: "does this say:  if a guard  gets an agent value of its act from a computable atom, as a sum or a day, then the agent is named in the body ?  or what?"; "finally!"; reported by Distributed #16, mail of 2026-12-28 18:16 UTC.

Wrong: An agent that a condition of the act names, and that is not a participant of the act, is named by a fact of the guard, which the act requires.  So the guard takes each such agent from a fact of its own, and never from a computable atom.
Right: Each agent that the conditions of an act name is a participant of the act, or is named by a condition on the guard.
Why: a trailing clause, "which the act requires"; a new term, "a fact of the guard", for a thing that has a name, a condition on the guard; and a negative tail, "and never from a computable atom".
Source: Udi, 2026-12-28 18:14 and 18:15 UTC, to Distributed #16: "which the act requires. - huh?"; "finally!"; reported by Distributed #16, mail of 2026-12-28 18:16 UTC.

Wrong: Each act then has one implication and one volition.
Right: Each act then has one implication.
Why: one implication has one head, and so one volition, and the second half says nothing.
Source: Udi, 2026-12-29 13:45 and 13:46 UTC, to Maths #50: "wtf, so one implication implies one volition. so why say it? this is Claudese!!!"; "NEVER say  A and B when A implies B !!!"; reported by Maths #50, mails of 2026-12-29 13:46 and 13:47 UTC.
