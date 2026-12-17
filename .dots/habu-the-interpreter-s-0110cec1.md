---
title: "The interpreter's name lookup builds its hash constants once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T06:43:46.779642+01:00"
---

Problem: (LFIND) and (FIND), hand-assembled in src/habu/habu1.f, rebuild the FNV prime and offset basis, 0x9e3779b97f4a7c15 and 0x3ffff every byte: 29.1M instructions on the Zen load, 20.5M of them repeats, plus 5.1M of task-field loads (2.6M repeats) (/tmp/jb-constcnt, master a26463d3); habu1.f is machinery being replaced (docs/design.md), so this is an acceptance case of the interpreter's replacement. Acceptance: the one interpreter's lookup holds its hash constants and task fields in registers across a name's bytes. Depends: none.
