---
title: "Keep LERP's float locals in d across its call-free loop"
status: open
priority: 2
issue-type: task
created-at: "2026-12-18T18:57:53.297886+01:00"
---

Problem: on Habu 90ff2c49 (after the float loop-head changes), LERP in src/lib/bspline.f still reloads its float locals from their slots each turn: 8 loads and 6 moves per call (float-call sizing, /tmp/jb-floatsize/report: annotated traces). HEAD-FLOATS/HEAD-CROSS keep a float cell a call-free loop reads, so this shape escapes them. Acceptance: the cause named from LERP's code (why its head keeps none: a call in the loop, the gate, a record cell, a class guess), then the loop body loading none of them; a code-dump test with LERP's shape failing on master; the 9351 programs identical. Depends: none.
