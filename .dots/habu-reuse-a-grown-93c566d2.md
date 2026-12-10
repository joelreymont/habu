---
title: "Reuse a grown vector's old slots in a region"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T23:25:16.958094+01:00"
---

Problem: in a SPARQL compile's regions (src/lib/sparql/region.f STACK-RESIZE ~:274, STACK-FREE) a vector that grows where it is not the newest record is copied and its old slots stay until the region ends; nested regions (emit-fold.f NESTED-REGION) stay open down a nest, so at emit-test's exists-optional-filters k=66 the clauses' condition vectors took 2,713 slots for 1,456 kept (ex70: /home/joel/carl-briefs/zen-load/ex70-report.txt). An earlier reuse in a REUSING region raised 29 peaks (region-give-back.md). Acceptance: dead slots of grown vectors are reused or not made (at exists-optional-filters k=66 the condition vectors hold no slot beyond those kept and one growth's); no compile peak up, no accepted limit down; SQL unchanged. Depends: none. Claim: unassigned.
