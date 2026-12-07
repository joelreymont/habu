---
title: Write a nested merged value once
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T22:09:19.885931+01:00"
---

Problem: in nested FILTER EXISTS levels that each bind ?x by an OPTIONAL, ?x at depth d is COALESCE(the depth d-1 value, x_d) (COALESCED-PAIR, src/lib/sparql/emit-binding.f:1128). The chain is linked once in memory, but WRITE-REL writes a linked rel in full wherever it is linked (write.f:44-56), and each level mentions ?x about 4 times (the OPTIONAL's ON meet and each FILTER conjunct). So the SQL grows with the square of the depth: exists-optional at k=83 (emit-test.f HEAVY-OPTIONAL-NEST) writes 4,387,981 bytes of SQL for a query of about 7K characters, which PostgreSQL must then parse and plan. Acceptance: the SQL of HEAVY-OPTIONAL-NEST grows linearly with k; PostgreSQL gives the same answers and plans it without writing the chain out again; the 1 MiB compile bound holds. Depends: none. Claim: unassigned.
