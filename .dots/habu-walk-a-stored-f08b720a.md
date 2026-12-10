---
title: "Walk a stored bind's casts once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T20:23:01.726633+01:00"
---

Problem: src/core/checker.f STORED-TERM-HIT (about :5616-5620 on 409c9215) runs two CAST-INTRO? walks at CAST-BOTH (ATOM-OUT?, then WIDTH-HIT?) whose traversal and pruning do not depend on the predicate, so one walk with both predicates gives the same answer. Acceptance: one walk per stored bind for both predicates; every verdict and message unchanged; the Zen load's STORED-TERM-HIT share falls. Depends: none. Claim: unassigned.
