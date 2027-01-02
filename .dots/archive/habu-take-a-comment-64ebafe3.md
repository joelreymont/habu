---
title: "Take a comment in a definer's name place whole"
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T21:48:15.445834+01:00"
closed-at: "2027-01-02T06:50:30.138923+01:00"
---

Problem: in hb --check, `variable \ note` with the name on the next line gives E-MISSING-NAME, then E-UNDEFINED at that name, which ends the file; only the first is the program's error. src/habu/interpreter.f NAME-REJECTED? reads on after the comment. Acceptance: one record, and the definitions after it are checked. Depends: none. Claim: unassigned.
