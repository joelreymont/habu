---
title: Spread a stored bind once across its levels
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T09:01:32.329691+01:00"
---

Problem: above about n=80 levels the reproducer's check grows quadratically: TV-HOLD! (src/core/checker.f, find by name) runs once per level and each run walks the whole bound term again (NO-SCOPE?* 38,142 calls at n=80, 116,782 at n=160), after commit e7f62aa2 made each walk visit a term once. Reproducer: /tmp/jerry-bugs/sth2-repro/rv*.f shape (STRUCTURE rvsp<a,b> FIELD x ^a FIELD y ^b ;STRUCTURE, defer RV-SP2 ( a -- ^rvsp<a,a> ), defer RV-BOX ( a -- a ^a ), : RV-GO 0 RV-SP2 ...n times... RV-BOX ! ;), measured in /tmp/jb-spread. Acceptance: a rule by which one walk skips a variable an earlier walk already spread into (with its life stated), so the check grows linearly in n up to n=320; every verdict and message unchanged on the 9351 programs; the Zen load (/tmp/jb-real6/run.sh zen) does not rise; the nine suites pass. Depends: none.
