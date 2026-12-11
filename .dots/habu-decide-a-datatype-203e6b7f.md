---
title: "Decide at parse whether a literal is a plain string"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T16:37:27.307830+01:00"
---

Problem: PLAIN? (src/lib/sparql/emit-parameter.f:111) compares a literal's datatype IRI's head and text with xsd:string on every use (7-28 PART@ calls per distinct; uni240 480 calls on 2 nodes, hunt prd), from the parse (TERM-NAMES, emit-candidate.f:167, before any plan) and from nine compile callers. RDF 1.1 makes "x" and "x"^^xsd:string one term. (KEPT-CLASS's reads are the literal's own two parts before the class it already keeps per datatype member: no recomputation.) Acceptance: the parse stores an xsd:string datatype as none; PLAIN? reads no IRI text; statements identical, or each corpus statement that differs listed with its answer and cost judged; no case's compile instructions up. Depends: none.
