---
title: Keep SPARQL path walks over 400 own-rows sources within 1 MiB
status: closed
priority: 2
issue-type: task
created-at: "2026-12-01T09:26:06.817223+01:00"
closed-at: "2026-12-01T16:08:45.063307+01:00"
---

Problem: on 400 sources each with its own rows table and subject shape, SELECT * WHERE{BIND(<urn:x> AS ?s) ?s <urn:p:1>* ?o1 . ... ?s <urn:p:k>* ?ok .} maps about 32 KB more per walk to compile (/tmp/carl-walk/w40.f 1,130,496 B, w48.f 1,392,640 B, with node branches built in regions), though the query is under 16,384 characters and accepted up to k=48. Acceptance: every accepted k of that shape, and of the same walks seeded by a triple or VALUES, compiles within 1 MiB with statements unchanged; an emit-test sweep family holds it. Depends: none.
