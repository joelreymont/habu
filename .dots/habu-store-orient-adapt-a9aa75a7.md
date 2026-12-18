---
title: "Store ORIENT-ADAPT's arguments once on entry"
status: open
priority: 2
issue-type: task
created-at: "2026-12-18T18:57:53.332763+01:00"
---

Problem: ORIENT-ADAPT (src/lib/predicates.f) stores its six float arguments to two separate sets of frame slots on entry, 12 stores where 6 would do (float-call sizing, /tmp/jb-floatsize/report). Acceptance: the cause in tier 0 named (two binds of the same cells, a replay's bind, a copy), the word storing each argument once, a code-dump test failing on master; the 9351 programs identical. Depends: none.
