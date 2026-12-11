---
title: "Resolve a literal's datatype once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T16:37:27.295233+01:00"
---

Problem: NODE-KNOWN (src/lib/sparql/emit-parameter.f:135) resolves a literal's datatype through NODE-DATATYPE$ (:99) on every use, 12-22 PART@ calls per distinct node on the Zen cases (/home/joel/carl-briefs/zen-load/prd-table.txt). Acceptance: each literal's datatype resolved once per compile; statements identical; compile instructions not up. Depends: none. Claim: unassigned.
