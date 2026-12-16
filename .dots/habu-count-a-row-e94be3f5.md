---
title: "Count a row's pushes with one word"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T09:18:32.948312+01:00"
---

Problem: ROW-PUSHES (src/core/checker.f near :7032-7036) and ROW-TERMS (near :11263-11267) are the same walk; callers near :30043, :30983, :30991, :30992 use ROW-PUSHES. Acceptance: one word, its callers moved to it, stage 3 = stage 4 and the 9351 programs identical. Depends: none.
