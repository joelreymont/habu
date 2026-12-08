---
title: Make no parameter a statement leaves unread
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T13:10:59.830626+01:00"
---

Problem: q1388, q1274 and q953 (zq-tender.jsonl) make parameters their final statement never reads, so EMIT lexes the statement a second time to renumber them (RENUMBER, src/lib/sparql/emit-parameter.f:197; 4-6% of those compiles). Cause unknown. Acceptance: the cause found; where a parameter is made for text the statement can be known not to hold, it is not made, so those compiles skip RENUMBER; statements byte-identical but for parameter numbers. Depends: habu-stop-rescanning-a-7690ca32.
