---
title: Size a nested text in one walk
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T10:25:55.387239+01:00"
---

Problem: MAX-BYTES+ (src/lib/sparql/emit-expression.f, from 'Size a settled text by its bound') asks MOST-BYTES at every level of a text, and MOST-BYTES walks that level's whole subtree, so a chain of k nested LCASE, UCASE and CONCAT calls costs about 2k^2/3 node visits: at the 253-deep limit a compile takes about 3x base32's (1,635 against 517 profiler samples, all of the rise in MOST-BYTES), and a 16,384-character query of such chains 3x. Acceptance: a form's bound is decided once; a 253-deep chain and a 16,384-character query of them compile in at most 1.1x base32's instructions; statements byte-identical; no peak up. Depends: habu-compile-a-coalesce-252a3930.
