---
title: Find why an unbound star walk times out
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:55:52.735556+01:00"
---

Problem: SELECT ?x ?y WHERE { ?x <urn:test:905>* ?y } LIMIT 10 over a chain of 200 plus 100,000 pairs (indexes on edge(p,s) and edge(p,o)) hits the 5 s timeout on master and after 'Start an unbound walk from its pairs', where p+ with LIMIT 10 reads 2 blocks. Acceptance: the cause found and fixed; the query answers within a few blocks. Depends: none.
