---
title: Cut what one quad source costs the planner
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T02:55:45.998074+01:00"
---

Problem: every SPARQL form the emitter writes, fenced or not, still costs PostgreSQL 0.5-0.9 MB of plan memory per quad source (STAR <zen:has> at window 1: 3,998 / 38,889 / 88,838 KB at 8 / 64 / 128 triples), so 64 MB of plan memory holds about 70 triples whatever the emitter does. Cause not isolated: knowledge.quad's indexes, each fence's subquery planned in one context, or each pull-up copying every LATERAL fence. Acceptance: the cause is measured and corrected where it is made; a 128-triple star plans in at most 32 MB with no corpus statement slower. Depends: none.
