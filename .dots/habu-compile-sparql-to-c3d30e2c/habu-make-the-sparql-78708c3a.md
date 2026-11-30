---
title: "Group a SPARQL union's records by origin once"
status: closed
priority: 2
issue-type: task
created-at: "2026-11-30T16:32:35.069613+01:00"
closed-at: "2026-11-30T16:42:13.187334+01:00"
---

Problem: src/lib/sparql/emit.f BRANCHES finds an item's origins with ORIGINS, a linear search per live choice (+WORK-ONCE, INDEXED?), then for each origin LIVE-OF and ORIGIN-SOURCE scan every choice again; at 400 sources ORIGIN-BRANCH takes 17.5% of a one-pattern compile (sampling profile), growing with sources squared. Acceptance: BRANCHES groups the item's live records by origin in one pass over them; statements unchanged; every compile still maps at most 1 MiB. Depends: none. Claim: unassigned.
