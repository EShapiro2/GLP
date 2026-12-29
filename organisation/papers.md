# Papers

A session reads this file before it proposes, shows or makes a change to a paper, to a contract's text or to a bibliography.  It reads the paper in full first.

## Consent

- **NO CONTRACT IS REVISED, NO PAPER IS REVISED, AND NO DEPENDENCY AMONG CONTRACTS IS CHANGED WITHOUT UDI'S EXPRESS CONSENT.**  A change to a contract's schemas or pragmas needs no approval: "no need to show them to me for approval".  Implementation Notes need no approval: "I dont need to approve implementation notes, remember that" (Udi, 2026-12-29 13:55 UTC, reported by GLP #21).
- A factual correction of a paper needs no approval: "no need to show me factual corrections (e.g. corrected numbers) for approval. remember that" (Udi, 2026-12-29 22:31 UTC, in Papers Grassroots, reported by GLP #23 and Childhood #4).
- "i approve edits to papers only via the co-work sessions responsible for them".  The threads of Papers Grassroots take the place of these sessions (Udi, 2026-12-29 20:13 UTC: "Instead of co-work for each paper, have one coordinator for all papers.").
- Edit a paper only when Udi asks; when he points out a fault, propose.
- **NEVER INVENT CONTENT WITHOUT UDI'S EXPRESS REQUEST OR APPROVAL.**  Text he gives goes in as he gave it.  When he says "use my text", paste it verbatim and flag any typographic normalisation.
- Never change, undo, reword or "harmonise" text that Udi wrote, edited or cut: his wording, spelling, capitalisation, punctuation and table cells are the text.  "harmonise the rest with my edit" changes the rest, never his text.
- A change to his text is made only as he approved it, marked.  Text he deleted is restored only with his express consent naming the text.
- Never write anything in Udi's name without his consent.

## Marked text

- **UDI APPROVES ONLY MARKED TEXT**: "i approve ONLY marked text".  This holds of a text drafted with him in chat, and of a text for another project's paper, marked against that paper's current text.
- **A PROPOSAL TO UDI NAMES WHAT IT PROPOSES AND OFFERS THE MARKED TEXT**: "I propose X; would you like to see marked text implementing X?".  Never ask him to approve a proposal that is not the marked text of the paper or the contract.
- **EVERY PROPOSED REVISION IS SHOWN TO UDI AS THE FULL ITEM, MARKED.**  Nothing else.  Always.
- Deleted text is `~~deleted text~~`, the tildes touching the text, with a space before the opening tildes and after the closing ones, as "to ~~Orga~~ Bob"; never U+0336.  Inserted text has U+0332 after every character.
- The text is formatted, never LaTeX (`udi.md`): "show me formatted marked text, with defined terms italicised".  No HTML tag, since the chat shows it as text.
- **MARKED TEXT IS SHOWN IN THE CHAT DURING DISCUSSION; A LARGE SET OF MARKED CHANGES IS SHOWN AS AN .md FILE.**  The file is marked as the chat is.  Each item is the full paragraph or definition, numbered, with its section; a note at the top names what is not shown.
- For such a file, make the changes in the working copy, uncommitted; send the file; ask "Q: Do you approve the N items?"; at his yes commit the working copy as it is.
- A proposal is precise and in textual order: insert, delete or replace, with only enough context to locate it.  When the paper is OK, say so.

## Overleaf

- Udi edits papers only in Overleaf; "done" means the edit is there.  "Pull" means Udi has pushed: pull and re-read.  "I edited" locks the file until it is pulled.
- **ALWAYS check that a paper is pushed in Overleaf before editing it on disc.**  Before a thread's first edit to a paper, ask Udi in one line to push it; then pull.
- After a push to a paper repo, ask Udi in one line to pull it in Overleaf: one repo, the paper of the exchange; the others wait until he turns to them.
- **"I AM DONE, PULL TO OVERLEAF."**  When you have revised a paper, say to Udi exactly "I am done, pull to Overleaf.", and only when the work is done: "if not done, keep working till done".
- No PDFs unless Udi asks.

## Versions

- Design decisions and comments go in `docs/`, never in the `.tex`.
- One source per paper: the short version by `\iffull` and `\full{...}{...}` (style guide, 38).
- The arXiv version is the paper's living authority; a paper under review goes to arXiv again after its revision.  Refer to our papers as if the repo's latest version is on arXiv.
- Cite only what is on arXiv or published: "we cannot reference unpublished work, only what is on arxiv, you can allude to ongoing work/in preparation".
- "If submitted version can have appendixes, then it will have the same content as the full version, except that some material is moved to the appendix.  For a short camera ready version, it refers to the arXiv ‘Full Version’ for all material it misses."
- A double-blind submission carries the material itself; its anonymised repo is in Coordination's `private.md`.
- Where a venue limits the appendix, the submitted version may leave to the full version the proofs and the machinery recalled from a published paper.  It carries the definitions and the statements, and cites the published paper: "since appendix length is limited, and the needed machinery has been published and can be referenced instead".
- The abstract of a paper under development is its specification.  A claim is not kept out of the abstract, hedged or put in the future tense because its work is not yet done; the work is brought up to the abstract.
- Submit to the next reasonable deadline.
- Before an upload, archive the comments in `docs/`, then strip them, hidden text and untypeset preamble.
- A comment in the source is answered as in the style guide's 34.
- Papers have no code appendix: all code is in GLP, and every program a paper presents typechecks and runs.
- A paper may print a program in a readable syntax that is not GLP's: "term form (readable surface syntax can be used in papers even uf not identical to actual syntax)".  The repo holds the term form, which must typecheck and run.

## Bibliography

- The source of truth is the Bib-Grassroots project in Overleaf.  The repo `EShapiro2/Bib-Grassroots` is Overleaf-authored: pull before touching it, push after.
- Need a key: use it in the paper, with no marker.
- Missing entry: ask Udi to pull Bib-Grassroots, append the entry at the end of `bib.bib` with `>>`, push, and tell him to pull Bib-Grassroots in Overleaf and refresh the imported `bib.bib` in the paper.
- 🔴 Append only: never modify, reorder or delete another's entry.
- 🔴 Never edit a paper repo's `bib.bib`, by hand, by a copy, by a merge or by a conflict's resolution: "you cannot touch bib in a project only in Bib-Grassroots!".  A merge or a pull that would change it stops, and Udi is told.
- A MISS is meaningful only right after a pull; a HIT always proves the key exists.
- 🔴 Never read `bib.bib` into context (~470KB): `grep` a key and read the one line back.
- 🔴 Every paper loads a package that sorts and compresses citation numbers (style guide, 26).
