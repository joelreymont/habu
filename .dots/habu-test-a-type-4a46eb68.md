---
title: Test a type on the subject row already read
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T17:22:53.112310+01:00"
blocks:
  - habu-keep-a-label-455b2f99
---

Problem: a type triple leaves its group for any triple that carries it (src/lib/sparql/emit-narrow.f CARRIER-PART), also one with no predicate match whose carrying column has no index, though the group reads the typed subject's own row: Zen corpus record 387 takes 68 to 540 ms where the type tested on that row takes 0.1. Over 190 such statements rewritten by hand none was slower; with carriers that match a predicate five were. Acceptance: such a type triple stays and no carrier with a predicate match changes; answers unchanged. Depends: 455b2f99.
