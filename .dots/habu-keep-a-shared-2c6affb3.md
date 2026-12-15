---
title: "Keep a shared block variable's kind on the trail"
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T11:35:22.692771+01:00"
---

Problem: E-INST-FROM's EN-VAR branch (src/core/checker.f, find by name) writes TVK!, MEM-SET, RAW-CELL!, TVO! and TVI! outside the trail, and the variable there can be a live block variable OWNB-SHARE shares (reached from CF-RECURSE-EFF), so an undo past the write may leave its kind, members or cell raised or lowered from what the trail restores elsewhere (found by the scope-mark lane, /tmp/jb-nscope, not reproduced). VREC-INST's VR-VAR NLINEAR-RAISE (f8102e9f) trails a write to a variable VREC-PUSH-FIELDS just minted, which no undo reaches (37cf190a). Acceptance: for the EN-VAR writes, a program whose verdict changes because an undo misses them is built, or the code shows no undo reaches a shared variable's write and the comment says so; each write an undo can reach goes through the trail, with a test that fails on master when a verdict changed; VREC-INST's minted-variable write is consistent with its comment; every other verdict and message unchanged on the 9351 programs; the Zen load not above master by more than 0.1%; the nine suites pass. Depends: none.
