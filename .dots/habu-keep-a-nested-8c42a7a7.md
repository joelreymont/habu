---
title: "Keep a nested walk's stamps apart from its caller's"
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T10:31:22.237599+01:00"
---

Problem: a walk that opens a quotation copy inside itself (Q-OPEN under NLINEAR-SPREAD*, SCOPED-TYPE?* and the other walks that still read through Q>) runs the open's walks in the same TWALK-GEN generation; where an outer and an inner walk both stamp with context 0, a term one stamped reads as passed to the other (TWALK-PASSED?), which may then skip a term it never walked and answer for it what the other found (found by the stage-1 lane of habu-open-a-held-cafdd056, /tmp/qopen1; not reproduced). Acceptance: every pair of walks that can run nested in one generation is listed with its contexts; for each pair that shares one, a program whose verdict is wrong is built, or the code shows why the shared stamp cannot change an answer; each collision that can is removed at its cause (a context per walk, or a nested walk in its own generation), with a test that fails on master; every other verdict and message unchanged on the 9351 programs; the Zen load does not rise; the nine suites pass. Depends: none.
