---
title: "Find why a FILTER's text plans at 500 KB a KB"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T15:01:08.515775+01:00"
---

Problem: optional-tests at 1,734 (m.peaks base41 line 239) plans in 582,523 KB and both-filters 20 at 147 / 40 at 68 (lines 242, 243) in 990,343 / 947,059 KB, about 500 KB per 1,000 bytes of condition text, against 54 for 1&&2... and 235 for COALESCE forms; master accepts all three. Acceptance: the cause found in what the compiler writes for these conditions, and the statement changed so the largest accepted size plans within 64 MB, measured with KB-ON. Depends: none.
