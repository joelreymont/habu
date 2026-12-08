---
title: "Read a dead match's every variant as live code does"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T02:46:46.143348+01:00"
---

Problem: src/core/check-walk.f DEAD-FORM-TOK? reads only a dead match's first variant as a name; a variant after `endof` is bound as a call, because the dead walk keeps no control frames (a dead `if` pushes none either). With `package PA public : FOO ( n -- n ) ; ;package`, the same package PB, and `using PA using PB`, `: GM ( n -- n ) exit match unv bar of 1 endof foo of 2 endof ;match ;` is E-USING-AMBIGUOUS for `foo`. Acceptance: every variant of a dead match is read as live code reads it, so GM is one E-DEAD-CODE at `match`; a test holds it. Depends: 7ddcc6d5. Claim: unassigned.
