---
title: "Delete the checker's unread storage fields"
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T10:41:49.678842+01:00"
---

Problem: src/core/checker.f ER-STORAGE-OFF-OFF, ER-STORAGE-N-OFF and ER-STORAGE-KIND-OFF (:11439-11441) are written by E-REC-INIT, CHECKER-STORAGE-BIND and CHECKER-STORAGE-DEFER (called from src/core/layout-buffer.f:332, :339, :583) and read nowhere: every effect record carries three dead cells and each buffer definer calls two dead words. Acceptance: the fields, their accessors and constants, the two words, their EXPORTs and calls are gone and the effect record is three cells shorter; the engine reaches its fixpoint and the checker tests pass. Depends: none.
