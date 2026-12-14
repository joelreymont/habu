---
title: "Screen a union only where a SubPlan test reaches it"
status: open
priority: 2
issue-type: task
created-at: "2026-12-14T13:15:15.836509+01:00"
---

Problem: the screen stack screens every union a tested level may pull up, though only a test PostgreSQL keeps as a SubPlan (a MINUS's NOT EXISTS, an EXISTS it cannot pull up) is copied into a pulled-up union's arms. An unneeded screen costs plan nodes on every SubPlan call. test/sparql/corpus/C-2.rq screens t2 and t3 inside screened t4 (x1.05 of master's instructions; x0.993 without them), and 253 of the corpus's 535 screened statements nest a screen. Predicting the SubPlan tests before they are written failed: +EXISTS-CALL (src/lib/sparql/emit-fold.f) picks the gated CASE and the past-window OFFSET 0 forms only at write time. Acceptance: a union of two arms or more is screened exactly where a condition PostgreSQL can copy into its arms holds a SubPlan as written, on its pull-up path; a union inside an isolated union's arm is screened only for its own arm's tests; C-2 at most master's instructions; a union at a level whose only test is a gated or past-window EXISTS keeps its screen; no corpus answer or rows worse, none above x1.10 of master's instructions. Depends: none. Claim: unassigned.
