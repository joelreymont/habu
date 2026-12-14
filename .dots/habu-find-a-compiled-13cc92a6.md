---
title: "Find a compiled call's record by its xt"
status: open
priority: 2
issue-type: task
created-at: "2026-12-14T10:42:31.827470+01:00"
---

Problem: `compile,` (COMPILE-CALL, src/habu/interpreter.f near :2502) calls XREF:ENTRY-REC (src/core/checker.f near :21053), which scans the dictionary from record 0 for the xt: 2,524 calls on the Zen load scan 10.48M records (about 4,153 each, 99k instructions per call), 1.17% of the load, growing with dictionary size (callers src/lib/fsm.f and the FFI generators). Measured on the Zen load, master dde1a38f (/tmp/jb-real6m/out). Acceptance: the record found without a scan (an index from xt to record kept where records are made, or the record the caller already holds), so the cost does not grow with the dictionary; the Zen load's instructions fall by about that share; output and the 9351 programs unchanged; warm equals cold; the nine suites pass. Depends: none.
