---
title: Read an outer-linked table by an index
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T22:49:02.315698+01:00"
---

Problem: in a kept EXISTS whose triple links to the enclosing row only through an end no index serves, the compile reads that triple first. RV2-u-f106-140's inner EXISTS with its UNION replaced by the plain triple ?v8 <urn:b> <urn:n:1486> reads f.e first, by COALESCE(f.term(oi),f.number_term(onum)) = the row's ?s: a Seq Scan of f.e per enclosing row (about 280 ms plain, 2.6 s grown). The raise of ROW-GIVEN? variables to OUTER-LINKED in NEW-RANKING and GIVEN-END? count such a link as given whether or not an index serves it. Acceptance: that query reads its tables by an index, with rows read not growing with f.e per enclosing row, on plain and grown; equal answers; no corpus statement slower; a test fails on today's SQL. Depends: none. Claim: unassigned.
