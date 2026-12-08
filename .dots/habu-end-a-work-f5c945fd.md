---
title: "End a work binding's SQL with it"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T10:25:55.425691+01:00"
---

Problem: WORK-BINDING and WORK-VALUE (src/lib/sparql/emit-plan.f) put a binding in the work arena while SET-CONSTANT (emit-binding.f, through TERM-ARG and NEW-SQL), KEEP-HELD and COMPUTE-VALUE (emit-expression.f) put its SQL in the plan's lasting texts: each constant a work binding takes leaves a rel and a piece, about 56 bytes, past the cut, so writers route constants and spread variables apart (+ARG-ROOT, WRITE-VALUE, LEAF+) and MADE+, STR-OF+ and +WHOLE-VALUE keep a rel per constant. Acceptance: a work binding's SQL is made in scratch texts on the work arena and ends at its cut; +ARG-ROOT writes every argument one way; statements byte-identical; no peak up. Depends: habu-compile-a-coalesce-252a3930.
