---
title: "Write a comparison's operands once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T22:12:31.511026+01:00"
---

Problem (inferred by a design read, not run): EQUAL+ (src/lib/sparql/emit-expression.f:936) calls PAIR-CLASS (emit-filter.f:271), which forms each operand twice (NATIVE-VALUE? :170, OPERAND-CLASS :247); NATIVE-PAIR+ (:913) writes a native operand's value through NATIVE-VALUE (:172) → VALUE-OF, and NATIVE+ (:794) → +NATIVE (:364) writes it again. NATIVE-IN+ (:846, IN-NATIVE :281) does the same. Where the store has a boolean root a comparison's value is itself native, so ((?x = 1) = true) = true ... writes the innermost comparison 2^d times; without one, the extra formings make it quadratic. Acceptance: a comparison forms and writes each operand once per write; on a store with a boolean root the VALUE-OF count for that nest grows linearly with depth; the SQL text is unchanged. Depends: none. Claim: unassigned.
