---
title: Evaluate a SPARQL BIND holding a subquery once
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T21:35:55.665934+01:00"
---

Problem: src/lib/sparql/emit-alias.f +ALIAS (:308) copies a BIND into each read (+COPIED :233), its size test (MOST-COPIED :315) counting one copy, not the reads; a BIND holding NOT EXISTS is then a separately planned SubPlan per copy (Zen corpus 1627: 39 NOT EXISTS of 3 distinct, 40 KB; computing them once as columns cut planning 32-34 to 25-27 ms). Acceptance: a BIND that holds a subquery is computed once, as +EVALUATED (:280) does; 1627's answer unchanged and its planning lower; no Zen corpus statement slower. Depends: none. Claim: unassigned.
