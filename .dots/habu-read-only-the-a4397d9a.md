---
title: Read only the bytes no item covers in the body walk
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T06:29:06.304526+01:00"
---

Problem: CHECK-SCAN-WALK (src/core/check-walk.f) spends about 133M instructions of its own on master's Zen load reading bytes: a token loop at 19 instructions a byte (58.0M), the gap read and `(` and `\` tests for every token though 16799 of 579248 open a paren span (21.3M), ITEM-AT? called per token though only define-word bodies carry items (about 20M), and a paren scan calling TBYTE=? per byte (13.5M); the reader itemizes only define-word bodies (1190 walks), so it has no token ends to hand over for colon bodies (design /tmp/jerry-bugs/bodywalk-design-result.md). Acceptance: the walk finds a token's end with REJECTION:TOKEN-LEN read over a pointer, tests a token's first byte before reading its gap, calls ITEM-AT? only while items remain and scans a paren span over a pointer; every verdict, message and position identical on the 9351 programs; the Zen load's instructions lower and cycles not higher. Depends: none.
