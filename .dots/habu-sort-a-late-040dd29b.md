---
title: "Sort a late join's page by a narrow key"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T00:54:37.144277+01:00"
---

Problem: where a LIMIT keeps many rows and a later OPTIONAL joins by hash, the document's second sort carries each row's keys beside its object, so a hidden key longer than the row's JSON costs more than the row number the document once sorted by: 100,000 rows with a hidden 1 KB key write 52,940 temp blocks against 27,994. Numbering the slice before the join writes 26,854, but adds a sort to every short page with a late OPTIONAL. Acceptance: the large case writes no more than the numbered form and a page of 100 rows gains no sort, with the order stated and never assumed; or closed with the measurement that shows no statement form gives both. Depends: none.
