---
title: Keep float record cells at a call-free loop head
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T16:42:54.760831+01:00"
---

Problem: under HEADS-KEEP-FLOATS a loop head keeps float vregs holding frame slots' cells only; a float cell of a record (a reading quotation's captured local, key < 0) reloads each turn because arm64's ENV-LOAD (src/habu/t0-arm64.f) fills only integer vregs, so HEAD-FLOATS skips it (review of the float loop-head change). Acceptance: such a cell is kept in a float vreg and restored at back edges as slot cells are; a code-dump test with a quotation reading a float local in a call-free loop, failing on master's engine; arm64 first with x86-64 and Wasm byte-identical; the 9351 programs identical. Depends: none.
