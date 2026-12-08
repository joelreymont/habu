---
title: "Bound a star's planning on a table with many indexes"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T02:25:56.153047+01:00"
---

Problem: on Zen's knowledge.quad (19 indexes, 4 leading on s,p and 2 on p) a 64-triple star read in GRAPH id:latest plans 149,338 KB at window 5, over the 64 MB SEARCH-BUDGET, while LEVEL-KB (src/lib/sparql/emit-plan.f) was fitted on stores with one index per table; planning memory grows with the access paths per relation. Acceptance: the window LEVEL-BOUND gives keeps every star up to the 1 MiB compile limit under 64 MB on carl_load36's quad, from what the store description states, with no runtime check; windows of Zen corpus statements of up to 32 triples unchanged. Depends: none.
