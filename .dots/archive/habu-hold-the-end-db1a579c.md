---
title: "Hold the end file's lock while hb-build reads it"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-31T18:39:54.022491+01:00"
closed-at: "2026-12-31T19:04:53.672102+01:00"
---

Problem: tools/hb-build-core.f WRITE-CHANGED gives its lock back before the build includes the end file, so two builds of hb itself from differing trees on one HABU_OUT can replace hb-build/<target>/end.f under its reader, which stops with E-UNREADABLE-SOURCE. Acceptance: a second build whose text differs waits until the first has read its end file, shown by a case in test/file-objects.f. Depends: none. Claim: unassigned.
