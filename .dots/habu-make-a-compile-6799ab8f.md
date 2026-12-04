---
title: "Make a compile's memory peak the same on every run"
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T01:29:18.299379+01:00"
---

Problem: the D8 worker measured the peak of emit-test.f's "256 role graphs" family at k=5 as 65536 on some runs and 131072 on others, on every tree, master included; inferred cause (unproven): the interns keys from ENTROPY:RANDOM (src/lib/sparql/syntax.f:701-702). A peak that changes with a random draw can push a compile near the 1 MiB cap into a rejection on one run and not the next. Acceptance: the same query compiles to the same peak on every run, for every size of the family. Depends: none. Claim: unassigned.
