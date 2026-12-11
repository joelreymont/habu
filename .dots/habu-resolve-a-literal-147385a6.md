---
title: "Find a datatype node's record without a scan"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T16:37:27.295233+01:00"
---

Problem: DATATYPE@ (src/lib/sparql/emit-parameter.f:49) scans every datatype member for the node on each call, and members are one per datatype node, so one per typed literal: bindc505's 505 literals make the lookup quadratic, and NODE-DATATYPE$ calls it on every NODE-KNOWN (q1388: 120 calls on 6 literals; hunt rd3, /tmp/carl-rd3). A vector by node costs memory the compile cap does not have (opt-nested-sum k=4164 peaks at exactly 1 MiB on master). Acceptance: DATATYPE@ finds a node's member through a hash index over the members, as PLAN-MERGE-INDEX serves merges (FIND-ENTRY, INDEX-NEWEST emit-plan.f:1548-1560); memory grows with members, not nodes; emit-test passes; statements identical; bindc505's and uni240's compile instructions down, no case's up. Depends: none.
