---
title: Properties for buffers, inflate and float helpers
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T10:13:25.468650+01:00"
---

Problem: byte-buffer-test's property never leaves the first page (byte-buffer.f:60); zlib truncation is tried on 5-byte streams only (test/zlib-source.f); tic6x float helpers get no random operands (test/tic6x-eabi.f); dynamic-buffer has no model check of reserve/store/release sequences; FBASIS:SCALE3 (fmath-basis.f:370) and FMATH ADD-, SUB- and MUL-BOUND have no exact checks; num-arithmetic-test's property (:153-167) only restates <, and net/model-test.f DIMS-PROPERTY (:2433) checks nothing a case does not. Acceptance: a property each against a model or exact arithmetic built in the test; the two restating properties are deleted. Depends: none.
