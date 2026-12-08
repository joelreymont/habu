---
title: Run a level's surplus past the level bound apart
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T15:01:08.589542+01:00"
---

Problem: with the planner stack, exists-siblings on 400 sources (master accepts 251, m.peaks base41 line 46) is rejected past 113 tables a level (LEVEL-BOUND, TOO-WIDE) though at 113 it plans in 17,004 KB, a quarter of a star's 61,603; minus-filters, exists-filters and shared-optionals likewise lose sizes master accepts (117, 169, 168 to 113, 114, 58), and so do opt-nested-spread (48 to 37; 55,239 KB at 48) and met-again-guarded (168 to 57; 33,157 KB at 58, 256,835 KB at 168), both by TOO-WIDE; a plain star of 114 or more patterns is rejected too, where master compiled emit-test's FIXED-WIDE at 169 triples (the stack cut it to 100), and a 158-table star half fenced plans under 64 MB (sparql-test.f STARS-IN). Acceptance: past LEVEL-BOUND the compiler runs the surplus siblings, or a star's surplus patterns, as a level of their own, as TOO-WIDE's text advises the user to, so these families compile at master's sizes, or met-again-guarded at the largest that plans within 64 MB, and plan within 64 MB, measured with KB-ON, and FIXED-WIDE is back at 169 triples. Depends: habu-keep-a-store-917cd7ef.
