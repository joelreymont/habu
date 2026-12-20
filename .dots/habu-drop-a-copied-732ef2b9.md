---
title: "Drop a copied word's dead store into its stack slot"
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T10:22:53.213217+01:00"
---

Problem (phil, 2026-12-20): when tier 0 copies PREAD into PREAD-EXACT (src/lib/db.f; copy words since 6cc8d235), the compiled code keeps a dead store into the copied word's `got` stack slot (10ad94c6 changed it but it remains); lean-habu's test/extract-aarch64-frame-transfer.py now pins the slot. Reproducer: build Zen master with hb 50cbe5a3 and disassemble PREAD-EXACT from the build's map. Acceptance: the copied code stores nothing nobody reads (the slot's store gone), a code-dump test pins it, and lean-habu's pin is updated by its owner after the install. Depends: none. Claim: unassigned.
