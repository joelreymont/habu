---
title: "Report a file's failure past a throwing exit action"
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T15:59:21.189002+01:00"
---

Problem: src/lib/at-exit.f RUN-ACTIONS runs each exit action under ERROR:TOP-LEVEL, so an action that throws a plain code (not a rejection) during a build's IMAGE-OUT (src/habu/linker.f ~6020, SPACE-EXIT) ends the build unplaced and hides the file's own failure; native builds too (cross-build review, 2026-12-22). Acceptance: the file's own failure is reported and the action's throw is placed at its file. Depends: the cross-build top-level stack (jb-xfs-int) landing. Claim: unassigned.
