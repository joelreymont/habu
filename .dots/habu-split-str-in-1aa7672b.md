---
title: "Split str in a quotation literal's declared effect as in a parameter's"
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T09:39:43.859778+01:00"
---

Problem: in a split-str file, a word's quotation parameter declared [ n str -- ] becomes [ n ^u8 n -- ], but a quotation literal declared ( n str -- ) keeps str, so passing the literal is rejected E-MISMATCH: /tmp/jerry-bugs/splitstr/repro.f (split-str / : X ( [ n str -- ] -- ) {: x :} 7 s" ab" x execute ; / : Y ( -- ) [: ( n str -- ) drop drop ;] X ;). Tender's test/tenderd/downloads-test.f keeps a ^u8 n quotation until this is fixed (stuart). Acceptance: a quotation literal's declared effect splits str exactly where a signature's quotation type does, in every position (inputs, outputs, nested); the reproducer loads and prints ok; a test beside the existing split-str tests; the 9351 checker programs keep every verdict. Depends: none.
