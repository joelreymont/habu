---
title: Make a condition index cost less memory per entry
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T05:47:48.626602+01:00"
---

Problem: a clause's condition index takes 8-16 bytes per condition (src/lib/sparql/emit-plan.f, CONDITION-SCAN-MOST), so at its instruction crossover of 8 conditions the index's 128 bytes per clause pushed exists-optional-filters past the 1 MiB compile bound (accepted size 70 fell to 67); the floor was raised to 16, which costs chain150 and filt890 2.5e-4 and 1.9e-4 more instructions. Acceptance: CONDITION-SCAN-MOST back at 8 with every HEAVY-FAMILY size at least today's and exists-optional-filters at 70 or more. Depends: none.
