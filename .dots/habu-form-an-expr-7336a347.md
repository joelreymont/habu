---
title: Form an expression once per plan
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T04:48:04.048803+01:00"
---

Problem: FORM-OF (NODE-FORM, emit-expression.f) still builds an expression's form more than once per plan, each build cutting the work arena after: an `=` or ordered conjunct and an IN once per walk of +CONJUNCTS and +IMPLIED (emit-filter.f), so twice per plan; an `||`'s leaf arms once for each column READS-COLUMN? tries; NATIVE-VAR's IF operands rebuilt; and emit-aggregate.f's ask-the-shape-then-write pairs (SHAPE-OVER and FORM-SHAPE-OF, FORM-SQL, +ORDER-TERM, SPREAD-OVER). Acceptance: an expression's form is built once per plan however often it is asked; statements identical; no peak up; no corpus case slower. Depends: none.
