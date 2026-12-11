---
title: "Write a relation's first FROM item in one word"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T11:23:12.651855+01:00"
---

Problem: ONE-ALIAS (src/lib/sparql/emit-table.f) fences a one-item level only where the relation recorded its first FROM item (FIRST-JOINED), and several words write a first item without recording it (FILE-LOOKUP, LEAD-MET, +KEY-GROUP's semi FROM, SCAN-READ's copy, the relations built over a +AS or +TABLE FROM at emit-fold.f:570/826/1266/3279, emit-walk.f:426, emit-union.f:1159, emit-aggregate.f:966, emit-arms.f:256/719/721/858/946, emit-table.f:1225/1588, emit.f:383); such a level keeps the holder the union shield's rule replaces. Acceptance: one word writes every relation's first FROM item and records it; no corpus or emit-test statement keeps a holder on a level whose FROM is one item. Depends: the union shield (Fence every level whose FROM is one item). Claim: unassigned.
