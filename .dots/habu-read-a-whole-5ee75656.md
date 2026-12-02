---
title: Read a whole source file through one word
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T18:51:42.334403+01:00"
---

Problem: four copies read a whole file by path with a stamp and the loader's errors (UNREADABLE-SOURCE, CHANGED-SOURCE): src/core/include.f, src/habu/verify-source.f QUIET-READ, tools/check-verify-core.f and src/lib/embed.f (once the EMBED:FILE cross-build fix lands). Acceptance: one core word does it and the four call it; behaviour and errors unchanged. Depends: the EMBED:FILE cross-build fix on master. Claim: unassigned.
