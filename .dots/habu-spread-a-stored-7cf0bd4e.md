---
title: Spread a stored bind once across its levels
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T09:01:32.329691+01:00"
---

Problem: above about n=80 levels the reproducer's check grows quadratically: TV-HOLD! (src/core/checker.f, find by name) runs once per level and each run walks the whole bound term again (NO-SCOPE?* 38,142 calls at n=80, 116,782 at n=160), after commit e7f62aa2 made each walk visit a term once. Reproducer: /tmp/jerry-bugs/sth2-repro/rv*.f shape (STRUCTURE rvsp<a,b> FIELD x ^a FIELD y ^b ;STRUCTURE, defer RV-SP2 ( a -- ^rvsp<a,a> ), defer RV-BOX ( a -- a ^a ), : RV-GO 0 RV-SP2 ...n times... RV-BOX ! ;), measured in /tmp/jb-spread. TV-HOLD!'s stored check (STORED-TERM-HIT > STORED-WALK > CAST-INTRO* / CAST-MAY-LINEAR*) also runs once per level and misses its memo every time, because STORED-HITS keys on the whole term, new at each level: CAST-INTRO* 1557/13726/51486 calls at n = 1/40/80, 27.2% of the run at n=320 with STORED-WALK 16.2%, against NO-SCOPE?* 11.3% and NLINEAR-SPREAD* 2.8% (/tmp/jb-spread2; master 791M/830M/979M/1563M instructions at n = 40/80/160/320). A rule that skips a variable an earlier walk spread into fails at U-REBIND/TV-REOPEN, REBIND-AGAIN, E-I-TV and RV!, which bind or raise marks outside TV-HOLD!'s walks. Acceptance: the stored check answers each closed subterm once (its memo reused for the subterms of a new term), so its calls grow linearly; then, measured, NO-SCOPE?* and NLINEAR-SPREAD* walk each term once across levels by a rule that keeps every fact with its life stated, so the check grows linearly in n up to n=320; every verdict and message unchanged on the 9351 programs; the Zen load (/tmp/jb-real6/run.sh zen) does not rise; the nine suites pass. Depends: none.

Joel 2026-12-15 (interview): start the redesign now (a design and an adversarial review of it before any build).
