---
title: Find top-level keywords without a scan
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T19:43:13.442347+01:00"
---

Problem: loading src/lib/unicode/decompose-data.f, CHECKER-RESOLVE:KEYWORD-END, TOP-KEYWORD-ID and STR:=CI take about 9% of the checker's self time: each top-level token is compared against the keyword list one by one. Acceptance: a token's keyword lookup costs the same whatever the list's length, verdicts and texts unchanged, decompose-data.f's load CPU measured before and after. Depends: none. Claim: unassigned.
