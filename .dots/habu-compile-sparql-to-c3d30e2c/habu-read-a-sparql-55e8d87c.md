---
title: Read a SPARQL store description in linear time
status: closed
priority: 2
issue-type: task
created-at: "2026-11-30T16:32:35.056242+01:00"
closed-at: "2026-11-30T16:36:20.701761+01:00"
---

Problem: src/lib/sparql/store.f SHAPE-INDEX finds a shape by comparing its name with every shape's, and CHECK-UNSCOPED compares each source with every record read before it, so READ-STORE, which runs on every compile, grows with the description's size squared: 1.8, 4.2 and 10.2 ms at 100, 200 and 400 sources (spark, minimum of 30). Acceptance: each lookup is by name through a map; READ-STORE's time grows linearly with sources; every compile still maps at most 1 MiB. Depends: none. Claim: unassigned.
