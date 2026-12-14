# A run of the cascade on Tic-Tac-Toe

- Contract: `Tic-Tac-Toe` (`tic_tac_toe` to the checker), its owner's two files `programs/gce/tictactoe/Tic-Tac-Toe.txt` and `programs/gce/tictactoe/Tic-Tac-Toe.glp`, copied here as they stood at `66a71895`.
- The paper: ` (not on this machine)` at `unknown`, for the paper's own record.
- Adopted from the Calculus: `programs/gce/tictactoe/Tic-Tac-Toe.txt` is the contract, its Logic pragmas and its Interface pragmas, and `programs/gce/tictactoe/Tic-Tac-Toe.glp` the full schemas as calculus/tools/adopt.py prints them from it (claude.md "Code", "The record of a contract adopted from the Calculus"; calculus/README.md, "Adopting a contract").
- Run on 2026-12-14 05:00 UTC by `cascade.sh tic_tac_toe`; the suite's Section CAS re-runs it and holds these files to what the tools print.
- Every source and every tool at this repository's `66a71895`; each artefact's source and tool:

| Artefact | Source | Tool | What it holds |
|---|---|---|---|
| `Tic-Tac-Toe.txt` | `programs/gce/tictactoe/Tic-Tac-Toe.txt` | copied | the contract, its Logic pragmas and its Interface pragmas |
| `Tic-Tac-Toe.glp` | `programs/gce/tictactoe/Tic-Tac-Toe.txt` | calculus/tools/adopt.py, copied from `programs/gce/tictactoe/Tic-Tac-Toe.glp` | the full schemas, the term the checker reads |
| `schemas.txt` | `Tic-Tac-Toe.txt`'s Logic pragmas | calculus/tools/adopt.py | the speech-act schemas compiled from the Logic pragmas |
| `full-contract.txt` | `Tic-Tac-Toe.txt` and the contracts it is written from | calculus/tools/adopt.py | the full contract, each clause labelled by its origin |
| `full-pragmas.txt` | the same | calculus/tools/adopt.py | the Logic pragmas' sentences, the relations applied |
| `flat.txt` | the same | calculus/tools/adopt.py | the flat text, the relations applied |
| `full-schemas.txt` | the same | calculus/tools/adopt.py | the schemas, the relations applied |
| `verdict.txt` | `Tic-Tac-Toe.glp` | programs/gsc, check/2 | the checker's verdict: `syntactically_grassroots` |
| `vmat.tex` | `Tic-Tac-Toe.glp` | programs/gsc, compile_contract/2 | the VMAT form, 9 displays, one per schema |
| `platform.vglp` | `Tic-Tac-Toe.glp` read by programs/gsc's as_read/2, and `Tic-Tac-Toe.txt`'s Interface pragmas | programs/vglp/cva/compiler, compile/5 and pragmas.sh | the canonical CVA platform, as printed |
| `platform.glp` | `platform.vglp` | glp_runtime's :emit | the platform compiled to GLP, as emitted |
| `interface.glp` | `platform.vglp` and `platform.glp` | programs/sglp/cva/interface.sh | the platform's interface in sGLP's term form |
| `run.log` | `platform.vglp` | programs/vglp/cva/tic_tac_toe, the plays with scripted persons, in the REPL | the plays' logs: play_tictactoe |
