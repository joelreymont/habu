---
title: Speed Tender's whole-project Zen query
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T20:46:43.808877+01:00"
---

Problem: the query Tender's main branch sends Zen for a whole project (3,904 characters, Zen corpus tender-now.jsonl line 2) takes 3.7 to 4.1 s where the store has 65 sources. PostgreSQL estimates its plan at 12.2 million cost units; the plan runs in about 0.4 s, so the estimate is far above the work and turns on JIT, which takes 2.4 s more. Acceptance: the estimates that are wrong are named and corrected where they are made, not fenced; the query's answer unchanged and its time within a tenth of the cheapest same-answer form written by hand, measured on a quiet machine with JIT off; no Zen corpus query slower. Depends: none.
