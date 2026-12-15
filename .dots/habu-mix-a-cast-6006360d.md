---
title: "Mix a cast instance's hash before masking"
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T09:01:32.397002+01:00"
---

Problem: CAST-INST-HASH (src/core/checker.f, find by name) folds whole terms with FNV:STEP and the bucket mask keeps only low bits, dominated by the 4 tag bits (inferred, not tested), so CAST-MAY-LINEAR*'s seen set degrades: CAST-SAME-INSTANCE? calls go 44,867, 261,473, 1,261,646 at n=40, 80, 160 of the reproducer, 25% of instructions at n=320. Reproducer: /tmp/jerry-bugs/sth2-repro/rv*.f shape (STRUCTURE rvsp<a,b> FIELD x ^a FIELD y ^b ;STRUCTURE, defer RV-SP2 ( a -- ^rvsp<a,a> ), defer RV-BOX ( a -- a ^a ), : RV-GO 0 RV-SP2 ...n times... RV-BOX ! ;), measured in /tmp/jb-spread. Acceptance: the bucket distribution measured and, if poor, fixed by mixing the hash before masking (as HIDX-MIX does), so CAST-SAME-INSTANCE? calls grow linearly; every verdict and message unchanged on the 9351 programs; the Zen load does not rise; the nine suites pass. Depends: none.
