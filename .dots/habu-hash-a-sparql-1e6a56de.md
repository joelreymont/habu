---
title: Hash a SPARQL name or term once
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:09:43.563727+01:00"
---

Problem: src/lib/sparql/terms.f FIRST-NAME and SHARED-TERM hash for the lookup and again to insert, and syntax.f RESIZE rehashes every entry when the table doubles, because a slot holds only a node index: about three SipHash runs per new name, 18-38% of a parse. Acceptance: each new entry is hashed once, parse measured lower, SQL byte-identical. Depends: none.
