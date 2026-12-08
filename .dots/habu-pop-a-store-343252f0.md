---
title: "Pop a store's inputs when it is rejected"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T01:31:28.266409+01:00"
---

Problem: a store or `atomic-cas` rejected before its step leaves its inputs on the checker's stack (src/core/checker.f CELL-STORE-TOK and ATOMIC-CAS-TOK, the early exits), so the rejection's inferred effect shows them as outputs. With `DEFLINEAR own`, `defer MKOWN ( -- own )` and `TYPED-VARIABLE NV n`, `: X ( -- ) MKOWN true 1 + drop NV ! ;` infers `-- own ^n`. Acceptance: it infers `--`, and so do a stale cell stored and an `atomic-cas` rejected the same way; cases beside the PDC ones in test/program-diagnostic-cover.f. Depends: none. Claim: unassigned.
