# Repos, git and records

A session reads this file before it adds a repo, deletes, renames or archives a file, undoes a commit, resolves a conflict, gives Udi a command, or writes a record, a rule or an attribution.

## Repos

- A thread that needs a repo of the table of `projects.md` adds it by add_repo, with push, and tells the coordinator, with no question to Udi: "i aprove all needs of all threads dont bother me".  The coordinator adds it to the project.
- A thread refused a repo sends the coordinator the tool's reason and goes on with the rest.
- A Cowork session reads GLP from the clone its settings line makes (`cowork-instructions.md`).  It adds its other repos by add_repo at Udi's yes to "I need EShapiro2/A.  Q: Do you approve?".
- A project's record, in its repo's `docs/`, holds its rules of conduct and its decisions.
- The GLP repo holds no archive.  A file nothing references is deleted, not archived; before deleting anything, measure what references it.
- A renamed project is renamed everywhere; its remote, main file and cite key stay.
- The site's papers are in `GLP/servers/peoplesweb/tools/papers.py`; who answers for each GLP directory is in `directories.py` there.

## Git and shell

- Never ask Udi to push what you can push yourself.
- Never undo another's commits without Udi's permission; on a conflict, STOP and report.  An Overleaf conflict is cleared by a restore to the last synced commit.
- A command for Udi is one one-liner, with real absolute paths, in one fenced code block, never inline backticks, which break zsh.
- A step of it that may be a no-op is joined with `;` or `|| true`.  Never a command that opens an editor or a pager; never ask Udi to paste output.
- If Udi does not paste back a command's result, he did not run it.

## Rules, records and attribution

- A durable working rule goes in the rule files, through Coordination; one that binds one project goes in that project's record.
- `#remember <something>` goes in the project's record, or to Coordination for the rule files, or in the paper if scientific.
- `(Udi, <date>)` only for his words to you or cited to you verbatim.  A thread's report is `(reported by <project>, <date>)`, evidence and not authority.
- What Coordination concluded is `(Coordination #N, <date>)`, never Udi's; a rule written on a session's report carries its writer's name.
- Strip an attribution you cannot source; a record you wrote is not a source.
