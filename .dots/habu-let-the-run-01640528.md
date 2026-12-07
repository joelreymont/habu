---
title: Let the run judge past a point the check left to it
status: open
priority: 2
issue-type: task
created-at: "2026-11-16T08:57:34.284612+01:00"
---

Problem: tools/check.f judges source past a top-level token it left to the run, where it can only guess how the rest reads, and its record stands in place of the run's:

- `s" : x ;" evaluate {: require :}`: the load is E-UNDEFINED at `{:` 1:20; check.f, plain and --all-errors, is E-MISSING-SOURCE at `:}` 1:31. With `nosuch` before `{:` the load is E-UNDEFINED at `nosuch` 1:20, check.f E-MISSING-SOURCE at `:}` 1:38.
- `s" : P ( -- ) parse-name drop ;" evaluate`, `P variable`, `: A ( -- n ) 1 ;`, `A .`, one a line: the load prints 1; check.f is E-RESERVED-DEFINITION at `:` 3:1.

A counted definer with no count, or a count of the wrong type, gets another record from check.f with no token left to the run. src/habu/verify-source.f takes the token before the definer as its count and judges the name and type first (`RECORD-LAYOUT-BUFFER`, :2933):

- `LAYOUT-BUFFER X n` and `TYPED-BUFFER X n`: the load is E-INPUT-UNDERFLOW at 1:1; check.f is E-BAD-STORAGE at the `n`.
- `true TYPED-BUFFER X n`: the load is E-MISMATCH at 1:6; check.f is E-BAD-STORAGE at 1:1.
- `TASK:+USERS X`, and `CWORK-BUFFER X n` and `CWORK-SPAN X n` after `require src/compiler/workspace.f`: the load is E-INPUT-UNDERFLOW at the definer; check.f is E-BAD-STORAGE.

Acceptance: for each program the load, plain check.f and the first --all-errors record are the same, and check.f passes where the load passes; a test pins them.

Depends: none. Claim: unassigned.
