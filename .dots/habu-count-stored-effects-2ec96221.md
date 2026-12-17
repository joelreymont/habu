---
title: Count stored effects instantiated with no variable
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T06:29:06.289842+01:00"
---

Problem: E-INST-FROM (src/core/checker.f) runs 1.67M times on the Zen load at 79.7 instructions; 98.9% instantiate an (offset, pool) instantiated before, a fresh instance per call (profile /tmp/jb-prof29/out six-repeats.txt). Acceptance: exact counts of the instantiations whose stored node holds no variable to freshen (so a copy equals a shared instance) and the instructions they spend, by caller; the dot then states the change or is dropped. Depends: none.
