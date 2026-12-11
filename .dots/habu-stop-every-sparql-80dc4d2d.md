---
title: Stop every SPARQL statement at its timeout
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T02:50:53.248185+01:00"
---

Problem: PostgreSQL's ExecShutdownNode walks a shared subplan once per SubPlan reference and checks no interrupt (perf of a stuck backend, 2026-12-11: 100% in ExecShutdownNode_walker / planstate_tree_walker_impl / InstrStartNode-InstrStopNode). Where Habu's SQL lets the planner copy a subplan test into each union arm at each nesting level, the walk grows exponentially with depth (U-16: 330M plan-state visits). Three such statements of the union-fence trial on zen-test uf10 ran 25+ minutes past an 8 s statement_timeout, ignoring cancel and terminate and blocking every DROP DATABASE on the server. On Zen one user query of this shape would hold a backend until the server restarts. Acceptance: every statement of the corpora (/tmp/carl-uf9/q, /tmp/carl-unre/q) and the deep union, MINUS and EXISTS nests to depth 32 ends within 1 s past a statement_timeout of 8 s on uf10, in the form Habu writes. Depends: habu-fence-every-union-7489f428. Claim: unassigned.
