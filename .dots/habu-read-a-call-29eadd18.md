---
title: "Read a call's arguments once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T16:37:27.318547+01:00"
---

Problem: NATIVE-ARGUMENT (src/lib/sparql/emit-expression.f:400) walks the call's argument list on every use through CALL-COUNT (expression.f:651) and ARGUMENT@ (:655): q953 30-41 PART@ calls per distinct (/home/joel/carl-briefs/zen-load/prd-table.txt). Acceptance: a call's count and arguments read once per use site's call node; statements identical; compile instructions not up. Depends: none. Claim: unassigned.
