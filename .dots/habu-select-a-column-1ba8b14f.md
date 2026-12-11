---
title: Select a column a level reads twice once
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T11:26:49.585628+01:00"
---

Problem: REPEATS? (src/lib/sparql/emit-table.f:1063, used by +SELECT-ONCE :1073) compares two bindings' SQL by pointer, and two reads of one column make two rels, so a tabled relation selects one column twice under two names: on FENCE-ROW-STORE, SELECT ?n ?m WHERE { ?x <urn:t> ?k . ?x <urn:na> ?n . ?x <urn:na> ?m . ?y0 <urn:t> ?k . ... ?y7 <urn:t> ?k } writes t1.a AS v2, t1.a AS v3. Acceptance: a tabled relation selects each column text once, its repeats named as the first (RELABEL-ONCE); that query selects t1.a once; no corpus or emit-test statement's answer changes, no SQL grows, and no HEAVY-FAMILY accepted size goes down. Depends: none. Claim: unassigned.
