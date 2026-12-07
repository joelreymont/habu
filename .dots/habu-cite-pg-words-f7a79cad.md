---
title: Cite pg words, not lines, in the pg specs
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T22:33:09.919138+01:00"
---

Problem: spec/PgRegistry.tla (45 sites) and spec/PgCancel.tla (29 sites) cite src/lib/pg.f by line number, and the citations no longer match (FINISH-SLOT is cited at pg.f:1071 but defined at :1059 on master ee4069b0), so a reader cannot find the code an action models. Acceptance: each citation names the pg.f word (and, inside a word, the branch) it models instead of a line, every named word exists in pg.f, and the specs' states and transitions are unchanged. Depends: none. Claim: unassigned.
