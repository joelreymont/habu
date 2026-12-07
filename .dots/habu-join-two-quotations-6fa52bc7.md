---
title: Join two quotations whose regions are minted per execution
status: open
priority: 3
issue-type: task
created-at: "2026-11-01T04:28:08.921881+02:00"
---

Problem: two quotation arms that each mint their own region cannot be joined. `defer OWN ( -- matrix<space-global,fresh-region-a,f32,f32> )` then `: P ( bool -- ) IF [: OWN ;] ELSE [: OWN ;] THEN execute drop ;` is rejected at THEN, E-RIGID-REGION-MISMATCH. Each execution of either literal mints a new region (test/rigid-region-suite.f C-QDIR :288), so neither arm promises a region the other lacks and the join is sound; the join compares the two literals' placeholder atoms in src/core/checker.f as if they were fixed regions. Acceptance: P is admitted, and the joined quotation still mints per execution, so executing it twice and passing both results where one region is required is rejected; a join of a quotation that mints with one that returns a region fixed outside it is still rejected; test/rigid-region-suite.f holds the three cases. Depends: none. Claim: unassigned.
