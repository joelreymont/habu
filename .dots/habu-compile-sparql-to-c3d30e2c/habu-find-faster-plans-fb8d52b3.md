---
title: "Find faster plans for Zen's slowest SPARQL queries"
status: closed
priority: 2
issue-type: task
created-at: "2026-11-29T12:18:22.098826+01:00"
closed-at: "2026-11-29T13:32:51.520964+01:00"
---

Problem: on Zen's sized fixture S3, S4, S6, F4, CH2 and K2's second arm (the 3 to 6 patterns on one subject and the chained queries measured beside Zen dot zen-estimate-zen-s-08094ba9's list) run nested loops chosen at an estimate of 1 row that return 10,000 to 50,000 (188 to 486 ms), and CNTg (2.2 s, the slowest) and V1 sort under enable_hashagg off (V1 sorts 254,975 rows into 2 groups). Acceptance: each one's wall as compiled against forms that change its plan (nested loops off, hash aggregation on, another written form), answers equal, and the cause wherever a faster plan exists. Depends: none.
