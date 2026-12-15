---
title: Print a shared inferred type once in a rejection
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T09:13:02.874887+01:00"
---

Problem: a rejection, and REC-SIG when it renders an unsigned word's record (REND-EFFECT > QREND > RPOS-NAMED?: 97% of an accepted program's time at n=16, /tmp/qopen-probe v8: `: QU 0 QQ^n ;`), that prints a full inferred type can print text exponential in the type's size when parts are shared: on the reproducer /tmp/jb-ptrstamp/rep/rq*.f the check's time grows 0.12 s at n=16 to 0.41 s at n=20 with flat memory, likely in printing the message (not measured). Acceptance: measured; if the message grows exponentially, a type part met again prints as a reference to its first appearance (or the message bounds what it prints and says so), with a test; every other message unchanged on the 9351 programs. Depends: none.
