---
title: Answer an EXISTS over two walks and an OPTIONAL in time
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T15:55:31.900316+01:00"
blocks:
  - habu-look-a-group-845f8e4d
---

Problem: test/sparql/corpus/wsol-opt.rq, SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a>* ?x . ?x <urn:a> ?d . ?x <urn:b>* ?e FILTER (?e = ?d) OPTIONAL { ?d <urn:c> ?h . { ?h <urn:c> ?g } UNION { ?h <urn:d> ?g } FILTER (EXISTS { ?g <urn:a> ?w } || ?g = ?e) } } }, answers in 719 ms on zen-test's carl_wsjj_plain and passes the 20 s statement_timeout on carl_wsjj_grown: its OPTIONAL, a union joined by arms over a CTE, is read whole for each solution, the case habu-look-a-group-845f8e4d describes. Acceptance: it answers within a second on carl_wsjj_plain and within ten times that on carl_wsjj_grown, with master's answers; no corpus statement reads more rows or runs slower. Depends: habu-look-a-group-845f8e4d.
