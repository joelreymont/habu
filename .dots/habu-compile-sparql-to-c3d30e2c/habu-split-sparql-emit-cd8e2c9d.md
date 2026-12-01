---
title: Split SPARQL emit.f by subject
status: open
priority: 2
issue-type: task
created-at: "2026-11-25T16:11:51.692643+01:00"
---

Problem: src/lib/sparql/emit.f is 10,000 lines of every subject of the compile, so a change's reach is the whole file. Acceptance: emit.f holds the query level alone and each other subject (the compile's records, bindings, candidates, pruning, triples, narrowing, tables, unions, FILTERs, items, reads, arms, aliases, walks, the fold, grouping) is its own file that requires what it calls, with its algorithm in its own header; no defer serves load order alone; the random corpus's statements and peaks are unchanged. Depends: none.
