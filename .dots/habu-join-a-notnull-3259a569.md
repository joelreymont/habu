---
title: Speed Tender's whole-project Zen query
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T20:46:43.808877+01:00"
blocks:
  - habu-carry-a-type-dddd506a
  - habu-meet-a-native-3d336ace
  - habu-write-equal-walks-4b5583f9
---

Problem: the query Tender's main branch sends Zen for a whole project (3,904 characters, Zen corpus tender-now.jsonl line 2) runs 627 ms without JIT where the cheapest same-answer form written by hand runs 62. Past what the dots it depends on and Zen's walk estimate correct, its prices take 160 ms against 11: a nested loop of 1,054 by 1,055 rows ties with a hash join in cost and wins on start-up cost, and the conditions read all 9,068 zen:when rows to use 1,054. Acceptance: the cause of that gap is corrected where it is made, not fenced; the query's answer unchanged and its time within a tenth of the hand-written form's, measured on a quiet machine with JIT off; no Zen corpus query slower. Depends: dddd506a, 3d336ace, 4b5583f9.
