---
title: "Type the plan's kept places"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T21:12:52.697935+01:00"
---

Problem: PLAN-NUMBERS, PLAN-KEPT and PLAN-PLACES (src/lib/sparql/emit-plan.f, beside the plan's fits) and the words reading them (KEEP-TERM, TEXT-PLACE, TERM-PARAMETER, SET-PLACE, MEMBER-PLACE) pack values into byte vectors at widths worked out by hand, against docs/forth-card.md section 4 (storage for typed elements states the type). Acceptance: they are typed vectors or structures; statements byte-identical over the corpus; no compile peak higher by more than one 64 KiB chunk and none above 1 MiB. Depends: none. Claim: unassigned.
