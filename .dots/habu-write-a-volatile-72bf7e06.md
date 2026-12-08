---
title: Write a volatile native text once
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T03:05:33.742501+01:00"
---

Problem: TEXT+ (src/lib/sparql/emit-expression.f:695-701) writes a native text that is not LEAF? three times, its size, its build and its generic call; where the text holds a volatile value (RAND() inside an EXISTS, the only way one reaches native text) each row evaluates it twice, so the size check and the value built come from different draws. Acceptance: a volatile native text is written once, one generic call as the nested case does; a statement for LCASE(STR(EXISTS { ... FILTER(RAND() < 0.5) })) holds the EXISTS once; other statements unchanged. Depends: the nested bounded text change (vssvktzn), which rewrites TEXT+.
