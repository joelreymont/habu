---
title: Bind an alias of itself as unbound
status: open
priority: 1
issue-type: task
created-at: "2026-12-08T01:21:29.726789+01:00"
---

Problem: BIND(?x AS ?x) with ?x unbound in its group counts as always bound: src/lib/sparql/emit-alias.f asks SURE? after +ALIAS added ?x to the relation's bindings, so ?x finds itself. ?s t:22 ?x . { ?s t:20 ?o BIND(?x AS ?x) } answers no row where BIND(?nope AS ?x) answers right, and alone it writes "x": null in the result. Acceptance: both answer as SPARQL says, held by sparql-test cases; every other statement unchanged. Depends: none.
