---
title: Plan each SPARQL walk in its own region
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T17:38:22.687969+01:00"
closed-at: "2026-12-02T18:58:46.935107+01:00"
---

Problem: K property-path walks plus a FILTER(1&&...&&N) chain filling a 16,384-character query map 1,064,960 B at K=35 and 1,261,568 at K=50 on emit-test's 400-source HEAVY-OWN-ROWS store: WALK-STEP (src/lib/sparql/emit-walk.f) plans each walk in the syntax arena, so its records outlive it, and WRAP's RELABEL column rels last the whole compile. Acceptance: every such query maps at most 1 MiB, tested in emit-test.f; SQL unchanged. Depends: none.
