---
title: Replay a float fetch as a float
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T02:04:16.844407+01:00"
---

Problem: src/habu/t0.f FLOAT-CELL? (:786-788) answers false for any replayed step, since a replayed step has no token for the checker's ^r fact (src/core/checker.f CELL-FETCH-TOK), so a copied word's `@` of a float cell loads an integer vreg and its float use moves it to an xmm; the step-bind fix (STEP-BIND's float mask, NDICT:BIND-VALUE) left fetches out. Acceptance: a replayed step carries whether each `@` reads a float, as STEP-BIND carries a bind's float cells, and the code dump of a copied word fetching a float (test/code-dump-arm64.f, beside CHECK-FLOAT-BIND) shows the load straight into a float register with no integer-to-float move. Depends: none. Claim: unassigned.
