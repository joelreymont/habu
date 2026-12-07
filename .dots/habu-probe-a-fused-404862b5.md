---
title: "Probe a fused union by a walk's start"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T00:42:35.498285+01:00"
---

Problem: a path whose steps are a union fused over one table cannot use an index on its start. JOINED-VARS (src/lib/sparql/emit-union.f) does not count the walk's start as joined, since BOUND-AFTER? answers false for a steps level, so +FUSED-RUN writes the start inside the VALUES rows and each step scans the whole table: `<urn:x> !(rdf:type)? ?o` on Zen's store reads about 849,460 buffers in 23 s, where the start written as the table's column reads 54 in 0.8 ms. Acceptance: a fused union in a walk's steps writes the walk's start as a column of the shared scan, that query probes the index, and no corpus statement reads more. Depends: the path seeds commit (078a0dd1) lands first. Claim: unassigned.
