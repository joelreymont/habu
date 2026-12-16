---
title: "Undo a trial's linear taints when the trial is taken back"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T01:50:59.664088+01:00"
---

Problem: the taint table's comment (src/core/checker.f near :1949-1951) says only a committed step appends an entry, but TRY-EFF (near :26614-26618) runs EFF-APPLY, whose LIN-EFF-PASS (near :20018) appends entries while OK holds, and the trial can still fail after that (SGBAD, or BASE-ONLY-OPEN? near :26592); TRIAL-SAVE and TRIAL-REST do not restore LTNT-N, and EN-COUNT counts pointee variables (EN-PTR near :19305), so an effect like ( ^a ^a -- n ) can leave an entry for a variable a failed trial minted. Unconfirmed that a program reaches it. Acceptance: a program that reaches it and the fix (LTNT-N restored when a trial is taken back) with that program as a test, or the reason from the code no failed trial leaves an entry, written as the table's comment. Depends: none.
