---
title: Stop rescanning a statement for its parameters
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T12:07:24.744908+01:00"
---

Problem: READ-PARAMETERS (src/lib/sparql/emit-parameter.f:529) re-scans the finished statement in MARK-READ and again in RENUMBER, tokenizing it two or three times: 3.3-11.9% of the compile (compile-hunt). Acceptance: the statement's parameter and CTE-name references known as they are written, no re-scan, statements byte-identical, the four Zen queries' instructions lower. Depends: habu-keep-host-sql-974b2eb0.
