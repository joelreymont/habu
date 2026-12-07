---
title: Point a carries rejection at its graph
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:55:52.668475+01:00"
---

Problem: src/lib/sparql/store.f CHECK-CARRY rejects a `carries` whose graph member names a graph with no type source of its p at the place of the p value, not of the graph member that is wrong. Acceptance: the rejection points at the graph value where the p names a type source of another graph; store-test holds the case. Depends: none.
