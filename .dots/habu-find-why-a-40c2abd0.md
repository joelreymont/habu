---
title: Find why a store client grows per edit
status: open
priority: 2
issue-type: task
created-at: "2026-12-24T21:33:20.732797+01:00"
---

Problem: Maki's service grows ~18.5 MB resident per 14-level edit (80 MB to 868 MB over 17 edits), in a mapped unlinked file in its files directory, inferred to be db.f's spill (OPEN-SPILL src/lib/db.f:873-907; tim, pocketfold-report.md:55). Acceptance: the cause found with a reproducer; resident memory per edit bounded by the edit's own pages once fixed. Depends: none. Claim: unassigned.
