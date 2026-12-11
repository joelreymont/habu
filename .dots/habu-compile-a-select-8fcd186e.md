---
title: Compile a SELECT of n expressions in linear instructions
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T16:52:12.474500+01:00"
---

Problem: with its lookups linear (7n+12, commit 13b98cd0), emit-test.f's "past MOST at the expression SELECT names" query (the case near emit-test.f:2724, driver /tmp/carl-rse/drive.f) still compiles in 21.3M instructions at 150 expressions and 211M at 500, about n squared; the cost is outside LOOKUP and not located (hunt rse, /tmp/carl-rse/sweep2.out). Acceptance: instructions per expression within 10% of each other at 150 and 500; statements identical. Depends: none.
