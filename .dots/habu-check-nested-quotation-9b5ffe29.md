---
title: Check nested quotation types in time linear in depth
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T21:35:18.628021+01:00"
---

Problem: a program of n W calls (W ( a -- [ a a -- ] ), /tmp/jb-hold/t/RUN2-n.f, TK2-n.f, EXE-n.f) has a type whose shared graph grows linearly in n, yet the checker's copies opened grow with n squared (16.6x from 16 to 64 levels) and its time with them (RUN2 16.1x, TK2 14.6x after fixed startup). Acceptance: from 16 to 64 levels, RUN2's, TK2's and EXE's instructions and time (less the empty program's) grow at most 5x; every verdict and message unchanged on the 9351 checker programs. Depends: none.
