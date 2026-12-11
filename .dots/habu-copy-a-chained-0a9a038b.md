---
title: "Copy a chained OPTIONAL's fields once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T11:05:35.858528+01:00"
---

Problem: since the chain form (c3824049), a nested OPTIONAL's fields are copied twice: COPY-FIELDS in OPTIONAL-ITEM (src/lib/sparql/emit-item.f:1249) into the arena and again in LASTING-STEP (emit-item.f:278) into the texts region, each with 328 bytes of spreads, plus CARRIER-FIELDS (emit-item.f:1214) 496 bytes per OPTIONAL; this is why opt-nested (HEAVY-OPT-NESTED) now grows faster than opt-sibling: 786,432 bytes at k=120 against 688,128. Acceptance: each chained OPTIONAL's fields are copied once; opt-nested's peak falls at k=60 and k=120; no HEAVY-FAMILY accepted size goes down and none peaks higher at its accepted size; every corpus statement and emit-test statement is unchanged. Depends: none. Claim: unassigned.
