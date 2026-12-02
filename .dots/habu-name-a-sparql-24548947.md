---
title: "Name a SPARQL query's constants in order"
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:32:48.007075+01:00"
---

Problem: src/lib/sparql/emit-candidate.f EACH-TERM walks SYNTAX-INTERNS's slots, and src/lib/sparql/syntax.f INTERNS-INIT keys the table's SipHash with ENTROPY:RANDOM, so TERM-NAMES hands the host the same query's constants in a different order on each run (one query gave ["sized:code","sized:"] and ["sized:","sized:code"] under one engine); the host's request text differs between runs of one query. Acceptance: a query's names come in the order its constants first appear, the same every run; SQL unchanged. Depends: none.
