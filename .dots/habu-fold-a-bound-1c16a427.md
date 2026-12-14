---
title: Fold a bound name once for both lookups
status: open
priority: 2
issue-type: task
created-at: "2026-12-14T10:42:31.866240+01:00"
---

Problem: HIDX-FOLD$ (src/core/checker.f near :15933) is 0.73% of the Zen load (962k calls, 5.6M bytes): CK-REC-BIND asks the package lookup and then the global lookup, folding the same name each time; 45-51% of keys are folded again within one definition. Measured on the Zen load, master dde1a38f (/tmp/jb-real6m/out). Acceptance: one fold per name per bind, the folded key reused by both lookups in the same call (no value kept across calls); the Zen load's instructions fall by about that share; output and the 9351 programs unchanged; the nine suites pass. Depends: none.
