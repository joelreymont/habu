---
title: Meet a maybe-unbound variable by index where bound
status: active
priority: 2
issue-type: task
created-at: "2026-12-08T23:10:44.430743+01:00"
---

Problem: a triple with a constant end written before the sub-SELECT that binds the variable maybe ties with it in CONNECT's ranking and is read whole (e2.rq: 1,169 pages, 1,569 on twice the store, measured before the derived table's and OPTIONAL's meets landed). Acceptance: e2.rq's pages do not grow with the store, measured on master first, with the tie rule (gate8) only if it still grows. Depends: none. Claim: unassigned.
