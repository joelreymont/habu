---
title: "Walk the pairs a closure's seeds scanned"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T16:26:59.231087+01:00"
---

Problem: a path whose seeds already read every pair of its predicate still looks up each step by a fenced index probe (src/lib/sparql/emit-walk.f PAIRS! sets WALK-ONCE only for nested walks): 15,069 probes over 5,359 edges in Zen corpus query 1627. Acceptance: such a walk joins the materialized pairs its seeds read; a walk from other seeds keeps its fence; answers unchanged and no Zen corpus query slower. Depends: none.
