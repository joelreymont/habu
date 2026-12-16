---
title: "Skip a call's fresh-key walk when its record has none"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T14:12:19.568803+01:00"
---

Problem: EFF-APPLY and CF-RECURSE-EFF (src/core/checker.f near :20300, :30030) run E-AK-BIND over the callee's whole input row on every call, to bind atoms with a key below 0; on the Zen load its 244,271 calls visit 1,045,261 nodes and find no such atom (0.31% of instructions, 0.39% of cycles; master c29adeb6). Sharing a callee's ground parts instead measured at most 0.09%, below the cost of its machinery. Acceptance: a record whose rows hold no such atom skips the walk, known from the record without a walk; exact (every verdict and message unchanged on the 9351 programs); the Zen load's instructions lower and cycles no higher. Depends: none.
