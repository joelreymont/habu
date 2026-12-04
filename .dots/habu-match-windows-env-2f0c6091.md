---
title: Match Windows environment names regardless of case
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T15:08:12.761463+01:00"
---

Problem: src/lib/spawn.f HAS-NAME? and SAME-NAME? compare names byte for byte, so on Windows a request row PATH and the parent's Path both reach the child, while Windows treats them as one variable. Acceptance: on Windows a request row replaces the parent's row of the same name in any case (a spawn-test case with PATH against Path); POSIX keeps exact compares. Depends: none. Claim: unassigned.
