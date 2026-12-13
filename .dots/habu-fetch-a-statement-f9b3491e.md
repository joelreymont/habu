---
title: "Fetch a statement row its subject's binder bounds"
status: active
priority: 2
issue-type: task
created-at: "2026-12-13T10:35:56.807788+01:00"
---

Problem: src/lib/sparql/emit-fold.f FETCH? (:3295) takes only a single triple with a fan and BOUND-BEFORE? (:3219) only a fan-holding triple as the subject's binder, so a statement pattern (?of rdf:subject ?lot; rdf:predicate tender:lot-of) whose ?lot an earlier statement pattern binds is joined plainly; PostgreSQL prices that join from table-wide counts (1/nd(quad.s), nd 142,019, times 0.5 for the seen_as test) and estimates rows=1 against 5,469, so a write-time walk (fact_written_p, 0.5 ms flat) becomes a read of every lot-of fact and a sort: 53 ms at 5,500 lots, 125 ms at 11,000, linear. Writing the lot-of read and its NOT EXISTS as the existing fetch form (CROSS JOIN LATERAL (... WHERE t1.c3 = t4.c2 ... OFFSET 0)) walks the index and probes per row: 0.8-1.9 ms flat, same answers (root cause and reproducer: /tmp/kzi/est, seed.sql, run.sh, q/vL; Tender's Discarded page slice). Acceptance: FETCH? and BOUND-BEFORE? also take a statement row read by rdf:subject with a constant rdf:predicate whose key-set member has a fan; the reproducer's b3 plans as vL, flat when the seed doubles, same answers; a sparql-suite case failing without the change; the corpus measure on plain and grown with no statement worse. Depends: none. Claim: agent=kevin workspace=.jj-ws.noindex/kevin-fetch.
