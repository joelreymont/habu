---
title: Parse an epoch from its UTC text
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T16:53:39.723590+01:00"
---

Problem: kai's make-work-order needs the day of a command's now, written by DATE:FORMAT-EPOCH-UTC, and would have to compose PARSE-YMD and PARSE-HMS itself. Acceptance: DATE:PARSE-EPOCH-UTC ( str -- option<n> ) (name: Joel 2026-12-03) in src/lib/date.f answers SOME epoch seconds for exactly YYYY-MM-DDThh:mm:ssZ (PARSE-YMD's and PARSE-HMS's rules, T at 10, Z at 19), NONE otherwise; it inverts FORMAT-EPOCH-UTC. Depends: none. Claim: unassigned.
