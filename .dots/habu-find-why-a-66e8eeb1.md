---
title: "Find why a type nested 20 deep hangs the checker"
status: open
priority: 2
issue-type: task
created-at: "2026-11-07T02:05:26.787384+02:00"
---

Problem: a deeply nested parametric type hangs the checker, so a short program neither loads nor is rejected. After `STRUCTURE sw-double<a> FIELD a a FIELD b a ;STRUCTURE`, the lines `1 TYPED-BUFFER ITEM sw-double<sw-double<...n...>>` and `: USE ( -- ) 0 ITEM drop ;` load at once when the type is 3 deep and in about two seconds at 16 deep, and give no answer in 20 seconds at 20 deep or more. Each level holds its argument twice, so the growth fits a walk that treats the type as a tree and visits 2^depth nodes where there are only depth distinct ones; the walk is not found yet, and it may be in the checker or in the storage layout (src/core/layout-buffer.f TYPED-BUFFER :609). An instance that deep also takes 2^depth cells by value, so past some depth the declaration cannot be laid at all. Acceptance: the cause is named and fixed there, with a walk that visits each distinct type once; a type whose instance cannot be laid is rejected at its declaration, with a message that says its size; at 20 and at 100 deep the program loads or is rejected within a second; a test holds both depths. Depends: none. Claim: unassigned.
