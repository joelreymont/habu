---
title: Meet a maybe-unbound variable by index where bound
status: active
priority: 2
issue-type: task
created-at: "2026-12-08T23:10:44.430743+01:00"
---

Problem: rows that leave every gated key unbound read the item's copy (src/lib/sparql/emit-table.f GATE-COPY), but a FILTER of the group that reads only variables the item binds always stays outside it, so each such row reads the uncut rows back: at an OPTIONAL (emit-fold.f GATED-SIDE; of: 12,834 + 2,390t pages against 5,383 at 2 unbound rows) and at a triple (emit-triple.f +ROW-FROM; tf: 72 ms to 1,675 ms at 10 unbound rows). And a triple with a constant end written before the sub-SELECT that binds the variable maybe ties with it in CONNECT's ranking and is read whole (e2.rq: 1,169 pages, 1,569 on twice the store, measured before the derived table's and OPTIONAL's meets landed). Acceptance: tf and of read at most 5,314 and 5,383 pages (9,397 and 9,466 on twice the store) with answers byte-equal to their ungated texts; e2.rq's pages do not grow with the store, measured on master first, with the tie rule (gate8) only if it still grows. Depends: none. Claim: agent=phil workspace=.jj-ws.noindex/ub3.
