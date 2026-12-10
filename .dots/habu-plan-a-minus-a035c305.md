---
title: Plan a MINUS piece once
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T03:19:25.904709+01:00"
---

Problem: src/lib/sparql/emit-fold.f MINUS-STEP (change nvyyzslt, mm2 stack) writes its NOT EXISTS, and under CASE each gated piece, with no PLAN-UNJOINED record and no OFFSET 0, which the EXISTS step (emit-fold.f, after POP-LEVEL: 'PostgreSQL plans an EXISTS it does not pull up twice, plain and hashed, and so all it holds; OFFSET 0 rules out the hashed plan') gives its pieces. So a gated MINUS piece, or a MINUS whose group holds an unjoined EXISTS, is planned twice (mm2c-report.txt, out of scope). Acceptance: MINUS-STEP records and honours PLAN-UNJOINED as the EXISTS step does; EXPLAIN of a gated MINUS and of a MINUS over an unjoined EXISTS shows one plan of each subquery; every other statement's SQL unchanged; no corpus case slower past 1 in 10,000. Depends: the mm2 stack (wmmsxxus, nvyyzslt) on master. Claim: unassigned.
