---
title: Fold first a union whose arms meet the outer row
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T22:32:39.351401+01:00"
---

Problem: in a kept EXISTS whose union meets the outer row, an arm of the earlier union that is a chain of triples (corpus JM-1's `{ ?m1 a ?y1 . ?y1 a ?o1 }`) fails LATE-MET? (src/lib/sparql/emit-union.f IN-ARMS?), so the union is linked outside its arms and that arm reads its first table whole per outer row: a joined read cannot take the meet after it is written. Acceptance: such an arm is compiled again under the met layer and meets the union's column inside it; JM-1 on the grown fixture reads at most 239,960 rows, answers equal to before; no corpus statement reads more rows than before. Depends: none.
