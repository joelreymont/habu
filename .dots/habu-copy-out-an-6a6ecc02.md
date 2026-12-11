---
title: "Copy out an OPTIONAL's kept branches and trail"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T11:19:05.125428+01:00"
---

Problem: OPTIONAL-ITEM (src/lib/sparql/emit-item.f:1252) still leaves its group's region open to the end of the compile where r keeps a union's branches (:1276) or an unfolded triple keeps a trail (:1286), though only the branches, or the triple, its columns and the trail's items, are read later; the rest of the fold's state in that region is held for nothing, as the lone triple's was before 'Frame a lone triple's OPTIONAL group'. Acceptance: both arms copy what is read later out via the work arena (as +REGION-GROUP :492 and COPY-UNFOLDED do) and end the region; a probe of k sibling OPTIONALs whose groups are unions, and one whose unfolded triples keep trails, peaks lower at k=60 and k=120; no HEAVY-FAMILY accepted size goes down and none peaks higher at its accepted size; every corpus and emit-test statement is unchanged. Depends: none. Claim: unassigned.
