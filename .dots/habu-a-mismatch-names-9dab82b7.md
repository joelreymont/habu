---
title: "Test that prose and JSON name type variables alike"
status: open
priority: 3
issue-type: task
created-at: "2026-11-10T19:25:35.131147+02:00"
---

Problem: no test holds that the prose and the JSON of one rejection give its type variables the same letters. With `STRUCTURE zpr<a,b> FIELD fst a FIELD snd b ;STRUCTURE`, `: ZPR-MK ( n n -- zpr<n,n> ) ZPR:MAKE ;` and `: T2M ( zpr<a,b> zpr<n,n> bool -- ) drop drop drop ;`, the definition `: SN-G2D ( n zpr<c,d> -- ) 1 2 ZPR-MK 3 T2M drop ;` is rejected at `T2M`, and both print expected `zpr<a,b> zpr<n,n> bool` and found `zpr<c,d> zpr<n,n> n`.

Acceptance: test/diag-position-test.f holds this program's expected and found, in prose and in JSON.

Depends: none. Claim: unassigned.
