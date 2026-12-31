---
title: "Keep two cold builds off each other's end file"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-31T16:55:15.120540+01:00"
closed-at: "2026-12-31T17:23:12.578835+01:00"
---

Problem (phil, Zen): two builds of one program started together in a cold object folder; one ends with E-UNREADABLE-SOURCE, changed while it was read, on the generated program-<hash>.f. tools/hb-build-core.f WRITE-CHANGED checks the file, finds none, and renames its own copy over the one the other build published and is reading. Acceptance: any number of builds started together, cold or over a damaged end file, all succeed. Depends: none. Claim: unassigned.
