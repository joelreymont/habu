---
title: Return FS paths that a later FS call cannot overwrite
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T18:19:01.934580+01:00"
---

Problem (lane jb-pathslots, 2026-12-20): FS:MKTEMP, FS:TEMP-DIR and FS:CURRENT-DIR answer a view into a task-local buffer (TMP-PATH-BUF and the like), so a caller that keeps that path across another FS call (REPLACE-STAGED's STAGE-RESERVE calls MKTEMP-DIR-IN, which writes TMP-PATH-BUF) sees it overwritten. Acceptance: every FS word that answers a path the caller keeps either answers one the caller owns or states in its contract that the view lasts until the next FS call, decided per word by what its callers do (search every repo that loads Habu); a test of the overwrite where one is kept. Depends: none. Claim: unassigned.
