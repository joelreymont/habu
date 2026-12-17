---
title: Declare that a word stays a call
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T14:02:26.927007+01:00"
---

Problem: nothing declares that a word stays a call, so code and tests that need a real call (a breakpoint or profiler sample on the word, a `called by` line, a stripped link dropping its calls) keep one by idiom: a trailing `exit ;`, or earlier an added `if` or quotation. As tier 0 copies more words into their callers (copy words holding calls 6cc8d235, flag-ending ones 7a82a30c, tim's if/else/then copies qzsvyuvy) each idiom stops working: COMPILE-READS:MISS, GDBLATE's LEAF and fixtures in engine-stack-debugger, gate-debug-lib, diag-position CHAIN-FIXTURE, file-objects K, memory-profile takes and code-dump-arm64 MAG have been changed for it twice today. Acceptance: a declared marker named `keep-call` (Joel 2026-12-17, interview), written after `;` as `immediate` is, that makes the word's every mention a call on every target and its record no copy word; every idiom above moved to it; a test that fails when a marked word is copied; docs/debugging.md's breakpoint and profiler passages name it. Depends: none.
