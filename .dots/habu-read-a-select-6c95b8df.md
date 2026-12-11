---
title: "Read a carrier's subject once per item pair"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T16:37:27.343509+01:00"
---

Problem: CARRIES-AT? (src/lib/sparql/emit-narrow.f:947), from CARRIER-PART (:1045) looping over item pairs and parts 0-2, re-reads item a's subject through ONE-NAME? (syntax.f:892) on each turn: 618 of q1388's 674 ONE-NAME? PART@ calls, 520 of q1274's 576, all 462 of q347's (hunt rd7, /tmp/carl-rd7). Acceptance: a's subject read once per CARRIES-AT? call, as SAME-AS? (expression.f:934) reads its subject; ONE-NAME? at most 1.1 PART@ calls per distinct on those cases; statements identical; no case's instructions up. Depends: none.
