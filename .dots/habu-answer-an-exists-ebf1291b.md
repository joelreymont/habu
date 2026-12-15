---
title: Answer an EXISTS over two walks within a second
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T15:55:31.900316+01:00"
---

Problem: SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a>* ?x . ?x <urn:a> ?d . ?x <urn:b>* ?e FILTER (?e = ?d) } } passes the 20 s statement_timeout on zen-test's carl_wsjj_plain (5,999 <urn:a> rows) on master 5e82aca4; with OPTIONAL { ?d <urn:c> ?h . { ?h <urn:c> ?g } UNION { ?h <urn:d> ?g } FILTER (EXISTS { ?g <urn:a> ?w } || ?g = ?e) } added inside the EXISTS it does too. Acceptance: both answer within a second on carl_wsjj_plain and within ten times that on carl_wsjj_grown, with master's answers; no corpus statement reads more rows or runs slower. Depends: none.
