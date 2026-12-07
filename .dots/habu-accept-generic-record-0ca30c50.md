---
title: Accept generic record-at at a kept storage size
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T12:25:41.052367+01:00"
---

Problem: a generic word's record-at, and F:AT, reject an argument narrower than a cell whose instance keeps the family's storage size, e.g. `STRUCTURE wz<t> FIELD a zo<t> ;STRUCTURE` at u8 and `wpr<u32>`; the concrete forms are accepted. Cause: MEMBER-CELLS (src/core/type-family.f:4343) and RECORD-AT-STEP (src/core/checker.f:25941) mark every product slot as one stored cell. Acceptance: the generic forms are accepted wherever the instance's storage size equals the family's and rejected where it differs or is open; record-at and F:AT agree; type-ctor-suite.f holds both. Depends: none. Claim: unassigned.
