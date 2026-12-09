---
title: Compile a COALESCE of computed IFs in 1 MiB
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:14:15.116940+01:00"
---

Problem: a COALESCE of several hundred IFs whose branches build text, under 16,384 characters, maps more than 1 MiB to compile on emit-test's TYPED-STORE: about 600 arms of IF(?x>?w,CONCAT(?w,?x),?x) 1,277,952 bytes, about 477 of IF(REGEX(?x,?w),CONCAT(?w,?x),?x) 2,719,744. Acceptance: an arm's argument holds bytes only from its form to its write; each at most 1 MiB, held by a heavy family in emit-test.f; statements unchanged; no other family's peak up. Depends: none.
