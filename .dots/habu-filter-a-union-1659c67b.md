---
title: Filter a union by a variable its branches leave unbound inside each branch
status: active
priority: 2
issue-type: task
created-at: "2026-12-12T03:12:22.725293+01:00"
---

Problem: a group joining an item that binds ?v with a UNION whose branches leave ?v unbound in some compiles the meeting as (t.v IS NULL OR c = t.v) on the union's derived table (src/lib/sparql/emit-binding.f ~1774; the header says such a meeting stays as it is), so PostgreSQL builds the whole union over the base and filters after. Tender's checklist read (tenderd/bidding.f CHANGED :645, in CONFIRMED-QUERY :662) does this and grows with every submission item and mark in the base: 112 ms at 20k items, 540 ms at 80k on the harness /tmp/kzi/cklslow (run2), cancelled at 5 s on prod1, so a confirmed lot's checklist answers 504. Acceptance: the branches that bind ?v are filtered by the outer binding inside the branch (the union evaluated per outer row or the constraint pushed into it), answers unchanged; a Habu test on the SQL shape; the harness's CONFIRMED-QUERY flat from 20k to 80k. Depends: none. Claim: agent=kevin-hunion workspace=.jj-ws.noindex/kevin-hunion.
