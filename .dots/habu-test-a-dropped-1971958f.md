---
title: Test a dropped cross-graph type row by answer
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:55:52.687841+01:00"
---

Problem: no sparql-test case answers GRAPH ?g { ?s <urn:p> ?o . GRAPH <urn:g1> { ?s a <urn:k> } } over two named graphs that each carry their own types, the query whose rows the former code dropped; only emit-test checks its statement text. Acceptance: a sparql-test case gives the right rows for it and fails on the code before 'Carry a type of another graph on a row'. Depends: none.
