---
title: Parse model.f component bits once to binary32
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T17:42:54.243133+01:00"
---

bin32 review (2026-12-20): src/lib/net/model.f:3832-3840 COMPONENT-BITS parses with F64-TEXT:PARSE and then F32:NARROW, rounding twice; a decimal just past a binary32 halfway point (e.g. 1.0000000596046447753906251, 26 digits) reads one ulp low. Use F64-TEXT:PARSE-F32 (nkptrtzz) and add a case that rounding twice misreads.
