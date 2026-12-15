---
title: "Find a shared type's root needs once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T10:03:18.875155+01:00"
---

Problem: ROOT-NEEDS* (src/core/checker.f near :14132) walks a type as a tree whenever root<x> is present, so a shared type may cost time exponential in its depth, as the stamped walks (e7f62aa2) did before; not measured (found by the design of habu-open-a-held-cafdd056, /tmp/qopen-probe). Acceptance: a reproducer with a shared argument under root<x> measured at several depths; if the walk grows faster than the type, it visits each param or quotation once per walk (TWALK-PASSED?/TWALK-PASS), with a test; every verdict and message unchanged on the 9351 programs; the nine suites pass. Depends: none.
