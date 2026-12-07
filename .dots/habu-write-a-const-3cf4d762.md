---
title: Write a constant REGEX pattern as a literal
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T20:15:47.296761+01:00"
---

Problem: a REGEX whose pattern is a constant writes it as a statement parameter, so a generic plan (a named statement run more than five times) calls `sparql.regex_match` per row as an SQL function and no trigram index serves the test; a custom plan folds it to `col ~ '(?s)^b'`. Acceptance: a constant pattern is written as an SQL literal or otherwise reaches the plan as a constant; EXPLAIN under plan_cache_mode = force_generic_plan uses the trigram index on a Zen-shaped store; answers unchanged. Depends: aeeef85f.
