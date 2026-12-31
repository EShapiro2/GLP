# The platforms of older records of simulations

Each directory has the platform of one record of the cascade, `cascade/<NAME>/<date>`, with the guards that it lacked.

The compiler refuses a clause that reads a value of a constant type more than once, unless a guard implies the value ground (TGLP, typed-constant-readers.tex; Udi, 2026-10-15).  Since GLP 5ac1175c2 the compiler finds each such clause.  Each platform here had 47 or 49 of them.  The manifest of a record of a simulation on such a platform names the directory here: "- platform: simulation/platforms/<NAME>-<date>".  The check of the record, `programs/sglp/cva/record.sh --check`, runs that platform.

| File | Content |
|---|---|
| `platform.glp` | the platform of the tag, with the guards and the copies below |
| `interface.glp` | the interface, printed by `programs/sglp/cva/interface.sh` from the platform.vglp of the tag and this platform.glp |

1. A refused clause has a guard `ground(X?)` for a variable X of its head.
2. For a variable that its body assigns, the clause has copies by `duplicate/n`.
3. The procedures `duplicate/n` are at the end of the file, as in the platforms that the cascade prints now.

The programs of the persons of GDO, `GDO_sglp.glp`, had 13 such clauses.  They have guards and copies too, in the records and in `programs/sglp/lbm`.

Each record that names a platform here was checked on 2026-12-30 with the compiler of GLP d1c6fa14c.  The part of each log that the check runs is as it was recorded.

The contract of the tag GSG was also compiled again by the compiler of that day.  Its new platform shows each atom of a state once, so the log would change.  So the platforms here are the recorded ones.

The four records of CSSN of 2026-10-25 have no platform here.  Their platform has the type `Widget`, which GLP has replaced by `Widget(T)`.  They need a new run.
