---
title: Move a value to its type after a call bound it through an own copy
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T16:58:28.360504+01:00"
---

Problem: : CS-OPT ( option<n> -- option<n> ) ; : ID ( a -- a ) ; : L1 ID 3 [: swap ;] execute CS-OPT ; is rejected E-MISMATCH (takes option<n>; the stack holds n a) while the same program without ID loads: once a call binds a value through its own copy, a later move of that value to a concrete type fails (found while letting a call's variable cells leave blocks apart; that change limits CALL-CELLS to repeated variables because of it). Acceptance: L1 loads; programs whose moved value does not fit stay rejected; CALL-CELLS can then give every variable cell its own variable. Depends: none. Claim: unassigned.
