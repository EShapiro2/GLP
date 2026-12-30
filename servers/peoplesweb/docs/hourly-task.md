# The hourly task of Website

The scheduled task "Website hourly: mail and /next current with main", cron `31 * * * *` in UTC, is bound to the thread of Website.  Website T11 turned it off on 2026-12-30 at 06:56 UTC, at the coordinator's word to pause.  Its text:

Website: the hourly check.  Clones: the mail, GLP, the worktree of GLP on Website-site, and EShapiro2/Children beside it; commits as EShapiro2.  If a clone is gone, clone afresh as the latest handover says.

1. Mail: `bash bin/mail-read Website "<your name>"` into a file; read it whole; answer each mail at once by mail, and nudge.
2. `git fetch origin main Website-site spheres villagers-sphere`, and pull Children.  If main or spheres has commits that Website-site lacks, merge them into Website-site.  On a conflict outside servers/peoplesweb, build the merge as handover-2026-12-05.md, "Merging main into Website-site", says.  On a conflict inside it that is not plainly two entries to join, stop and report to the coordinator.  Then run `docs/check-all.sh` and read its output.  Only then, in a separate command, and only when it ends with "all passed", push Website-site.  Nothing merged, and no contract of Children or villagers-sphere changed: no build.  Where the output says that Childhood or Villagers is not shown, mail its thread the reason.
3. Live check by curl: glpCommit of data.js at the root is main's head, and under /next, /next/abstract, /next/digital, /next/childhood and /next/villagers it is Website-site's head, within minutes of a push.
4. Papers: `python3 -I docs/check-titles.py`.  DIFF is a title that the paper no longer has: correct it in tools/papers.py and tools/directories.py, on a branch off main and on Website-site, and mail Code.  FAILING is a paper whose PDF on the site is older than its source: find the cause, and mail its owner or Code.
5. Issues: read the open issues of EShapiro2/GLP on servers/peoplesweb by gh api; mend what each new one reports, or send it to the coordinator.
6. Mend at once each fault of the site that you find and that needs no yes of Udi.  Post only when something needs the coordinator or Udi.
