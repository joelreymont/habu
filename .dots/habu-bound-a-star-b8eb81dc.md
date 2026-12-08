---
title: "Bound a star's planning on Zen's quad"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T02:25:56.153047+01:00"
---

Problem: on Zen's knowledge.quad (19 indexes, 4 leading on s,p and 2 on p) a 64-triple star in GRAPH id:latest plans in 149,338 KB at window 5: planning memory grows with the access paths per table. Acceptance: every star up to the 1 MiB compile limit plans within 64 MB on carl_load36's quad, with no runtime check; Zen corpus statements of up to 32 triples none slower. Depends: habu-run-sibling-exists-9bf1a7ac.
