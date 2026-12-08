---
title: "Compile a walk's later steps from their start"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T06:56:29.080899+01:00"
---

Problem: a walk's further steps (src/lib/sparql/emit-walk.f WALK-CTE) and its first steps from seeds the solutions so far give (+FIRST-ARMS) meet their start at the steps union's level, in the union's shape: where that shape is generic, every source is scanned at each step, and the an route (AN-PART..ROOTS!, p.an, p.ag) exists only to work around it. Acceptance: both compile with their start, each source meeting it in its own column and a source that cannot hold it left out (emit-test cases); answers unchanged; on Zen's tenders store <urn:zen:317866> !(rdf:type)+ ?o and ?s !(rdf:type)+ <urn:zen:2383978> read index probes, not scans; the an route deleted; compiles within 1 MiB. Depends: none.
