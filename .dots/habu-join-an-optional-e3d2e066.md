---
title: "Join an OPTIONAL's triples before the outer row"
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T00:43:50.288706+01:00"
---

Problem: an OPTIONAL holding two triples, or a nested OPTIONAL, compiles to LEFT JOIN (fact CROSS JOIN direct) ON ...; PostgreSQL re-reads every fact of the base for each outer row: 0.73-0.93 s on a base of 6,155 facts (1.12 M probes), measured through Zen's compile path on a copy of carl_load with two published versions of one source. Acceptance: such a statement runs within the spread of a hand-written equivalent's time, answers unchanged, the cause shown at the emitter word that writes the form. Depends: none. Claim: unassigned.
