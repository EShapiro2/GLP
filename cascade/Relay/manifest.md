# A run of the cascade on Relay

- Contract: `Relay` (`relay` to the checker), its owner's two files `programs/examples/rendezvous/Relay.txt` and `programs/examples/rendezvous/Relay.glp`, copied here as they stood at `3af31427`.
- The paper: `/Users/udi/Grassroots/GNA (not on this machine)` at `unknown`, for the paper's own record.
- Adopted from the Calculus: `programs/examples/rendezvous/Relay.txt` is the contract, its Logic pragmas and its Interface pragmas, and `programs/examples/rendezvous/Relay.glp` the full schemas as calculus/tools/adopt.py prints them from it (claude.md "Code", "The record of a contract adopted from the Calculus"; calculus/README.md, "Adopting a contract").
- Run on 2026-12-13 05:37 UTC by `cascade.sh relay`; the suite's Section CAS re-runs it and holds these files to what the tools print.
- Every source and every tool at this repository's `3af31427`; each artefact's source and tool:

| Artefact | Source | Tool | What it holds |
|---|---|---|---|
| `Relay.txt` | `programs/examples/rendezvous/Relay.txt` | copied | the contract, its Logic pragmas and its Interface pragmas |
| `Relay.glp` | `programs/examples/rendezvous/Relay.txt` | calculus/tools/adopt.py, copied from `programs/examples/rendezvous/Relay.glp` | the full schemas, the term the checker reads |
| `schemas.txt` | `Relay.txt`'s Logic pragmas | calculus/tools/adopt.py | the speech-act schemas compiled from the Logic pragmas |
| `full-contract.txt` | `Relay.txt` and the contracts it is written from | calculus/tools/adopt.py | the full contract, each clause labelled by its origin |
| `full-pragmas.txt` | the same | calculus/tools/adopt.py | the Logic pragmas' sentences, the relations applied |
| `flat.txt` | the same | calculus/tools/adopt.py | the flat text, the relations applied |
| `full-schemas.txt` | the same | calculus/tools/adopt.py | the schemas, the relations applied |
| `verdict.txt` | `Relay.glp` | programs/gsc, check/2 | the checker's verdict: `syntactically_grassroots` |
| `vmat.tex` | `Relay.glp` | programs/gsc, compile_contract/2 | the VMAT form, 9 displays, one per schema |
| `platform.vglp` | `Relay.glp` | programs/vglp/cva/compiler, compile/5 | the CVA compiler's refusal, and no platform.glp and no run |

What the tools refused or lacked:
- platform: %% not compiled, having no pragmas(relay)
