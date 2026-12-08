---
title: Meet a maybe-unbound variable by index where bound
status: active
priority: 2
issue-type: task
created-at: "2026-12-08T23:10:44.430743+01:00"
---

Problem: a triple meets a maybe-unbound variable by index where the row binds it (src/lib/sparql/emit-triple.f +ROW-FROM), but a derived table (emit-table.f JOIN-TABLE) and an OPTIONAL (emit-fold.f +OPTIONAL-TABLE) still meet it by (v IS NULL OR v = t.s), which PostgreSQL tests row by row, so the meet reads every stored row the pattern matches for each row; and a triple with a constant end written before the sub-SELECT that binds the variable maybe ties with it in CONNECT's ranking and is read whole (1,169 pages, 1,569 on twice the store). Acceptance: each such meet reads pages that do not grow with the store when its rows bind the variable, answers unchanged where some rows leave it unbound. Depends: none. Claim: agent=phil workspace=.jj-ws.noindex/phil-gate6.
