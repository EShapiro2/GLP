# A run of the cascade on Chess

- Contract: `Chess` (`chess` to the checker), its owner's two files `programs/gce/chess/Chess.txt` and `programs/gce/chess/Chess.glp`, copied here as they stood at `57658670`.
- The paper: ` (not on this machine)` at `unknown`, for the paper's own record.
- Adopted from the Calculus: `programs/gce/chess/Chess.txt` is the contract, its Logic pragmas and its Interface pragmas, and `programs/gce/chess/Chess.glp` the full schemas as calculus/tools/adopt.py prints them from it (claude.md "Code", "The record of a contract adopted from the Calculus"; calculus/README.md, "Adopting a contract").
- Run on 2026-12-14 06:04 UTC by `cascade.sh chess`; the suite's Section CAS re-runs it and holds these files to what the tools print.
- Every source and every tool at this repository's `57658670`; each artefact's source and tool:

| Artefact | Source | Tool | What it holds |
|---|---|---|---|
| `Chess.txt` | `programs/gce/chess/Chess.txt` | copied | the contract, its Logic pragmas and its Interface pragmas |
| `Chess.glp` | `programs/gce/chess/Chess.txt` | calculus/tools/adopt.py, copied from `programs/gce/chess/Chess.glp` | the full schemas, the term the checker reads |
| `schemas.txt` | `Chess.txt`'s Logic pragmas | calculus/tools/adopt.py | the speech-act schemas compiled from the Logic pragmas |
| `full-contract.txt` | `Chess.txt` and the contracts it is written from | calculus/tools/adopt.py | the full contract, each clause labelled by its origin |
| `full-pragmas.txt` | the same | calculus/tools/adopt.py | the Logic pragmas' sentences, the relations applied |
| `flat.txt` | the same | calculus/tools/adopt.py | the flat text, the relations applied |
| `full-schemas.txt` | the same | calculus/tools/adopt.py | the schemas, the relations applied |
| `verdict.txt` | `Chess.glp` | programs/gsc, check/2 | the checker's verdict: `syntactically_grassroots` |
| `vmat.tex` | `Chess.glp` | programs/gsc, compile_contract/2 | the VMAT form, 14 displays, one per schema |
| `platform.vglp` | `Chess.glp` read by programs/gsc's as_read/2, and `Chess.txt`'s Interface pragmas | programs/vglp/cva/compiler, compile/5 and pragmas.sh | the canonical CVA platform, as printed |
| `platform.glp` | `platform.vglp` | glp_runtime's :emit | the platform compiled to GLP, as emitted |
| `interface.glp` | `platform.vglp` and `platform.glp` | programs/sglp/cva/interface.sh | the platform's interface in sGLP's term form |
| `run.log` | `platform.vglp` | programs/vglp/cva/chess, the plays with scripted persons, in the REPL | the plays' logs: play_chess |
