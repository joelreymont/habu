---
title: Reject a constant REGEX pattern under a generic plan
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T20:15:47.296761+01:00"
---

Problem: a REGEX whose pattern is a constant writes it as a statement parameter (src/lib/sparql/emit-parameter.f STRING+), and src/lib/sparql/runtime.sql rejects a constant pattern while planning only where PostgreSQL treats it as a constant: Habu's PG:SEND plans the unnamed statement custom, but a host that runs a named statement gets a generic plan after five runs, where the pattern is a parameter, so a bad pattern is rejected at a row and whether the trigram index serves `~ sparql.regex_operand($k,$m)` is not measured. Acceptance: under plan_cache_mode = force_generic_plan a constant bad pattern is rejected before any row and EXPLAIN uses the trigram index on a Zen-shaped store, or the pattern reaches the plan as a constant; answers unchanged. Depends: none.
