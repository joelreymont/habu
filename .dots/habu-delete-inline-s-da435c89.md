---
title: "Delete INLINE's unreachable code 72 arm"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T17:53:13.642858+01:00"
---

Problem: src/habu/t0.f INLINE's `72 of a CELL1 CELL-W true FETCH true endof` cannot be reached: OPS-MAP maps no operation to code 72 and START-OP answers only codes OP-MAP recorded (found by the float-argument re-review; true on master). Acceptance: the arm is deleted (or, if a code 72 operation is meant to exist, OPS-MAP maps it and a test reaches it); the 9351 programs identical; x86-64 and Wasm byte-identical. Depends: none.
