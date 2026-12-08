---
title: "Know Windows roots in the loader's other path words"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T20:42:27.764163+01:00"
closed-at: "2026-12-08T10:02:41.134168+01:00"
close-reason: "stale: no longer applies"
---

Problem: src/core/include.f CANON-PREFIX (:678-685) canonicalises the first byte as a path's root and floors at 1 (on Windows it tests "C"); EXISTING-PARENT's help names /; DIRNAME (:740) answers . for C:a; UNDER (:1487) assumes a leading /; src/core/requires.f SPELLED (:440-444) would spell ../..C:/x when two paths' roots differ, once SHARED answers 0 for them (the Windows engine line's PATH-ROOT change). Acceptance: each uses PATH-ROOT-END and PATH-SEP? as PARENT-U and SHARED do on that line, SPELLED writes the absolute path when roots differ; a windows-x86-64 probe on pulsar gives each word's Linux answer for the same path with C:/ in place of /. Depends: the Windows engine line (Know Windows roots in the core's paths). Claim: unassigned.
