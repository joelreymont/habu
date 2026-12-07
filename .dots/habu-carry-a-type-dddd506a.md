---
title: Carry a type of another graph on a row
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:53:45.434046+01:00"
---

Problem: a slot's `carries` (src/lib/sparql/store.f) answers only the type source of the slot's own graph, so a role graph's row (GRAPH <urn:zen:offer> { ?s zen:has ?o } ?s a t:supplier) joins the node table for each type, estimated at 5 rows where 93 come, and the short query Tender's main branch sends Zen (corpus tender-now.jsonl line 1) exceeds Zen's 5 s; with the kinds tested on the row it takes 1.3 s, and 58 ms with Zen's walk estimate corrected. Acceptance: `carries` may name the graph whose type source it answers, the statement then reads no type source for such a triple, answers unchanged. Depends: none.
