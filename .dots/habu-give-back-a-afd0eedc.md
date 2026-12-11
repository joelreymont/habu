---
title: "Give back a binding's replaced spread"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T07:07:05.556344+01:00"
---

Problem: COLUMN-SPREAD (src/lib/sparql/emit-binding.f) allocates in SYNTAX-AL, which lasts the compile; each re-spread by SET-COLUMN (emit-table.f, from +LATERAL-SELECT) leaves the old spread live: 26.8 KB at 80 and 41.2 KB at 120 sibling OPTIONALs (226 spreads, lane pfmem's trace). COPY-BINDING shares spread pointers, so a spread may have other holders. Acceptance: a spread no binding reads any more is given back where the compile's later requests take from; statements identical; no peak rises and the 120-sibling peak drops. Depends: none.
