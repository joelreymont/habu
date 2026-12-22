---
title: "Keep hb-build from crashing at a top-level SOURCE-ROOT:POPPATH"
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T11:33:27.463970+01:00"
---

Problem: a file calling SOURCE-ROOT:PUSHPATH, FILE-ROOT!, require, SOURCE-ROOT:POPPATH at its top level loads under hb --load (rc 0) but crashes hb-build (rc 74, E-MEMORY-FAULT at address 0 in POPPATH, 'source root: cannot release a root mapping') at Habu 3006a385 (stuart, reproducer /tmp/stuart-poppath/report.md). Acceptance: the cause found and fixed; the reproducer builds and its program runs; a test. Depends: none. Claim: jerry, lane jb-poppath.
