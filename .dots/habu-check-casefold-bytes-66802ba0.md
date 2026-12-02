---
title: Check casefold bytes in the fold property
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:36:24.907707+01:00"
---

Problem: src/lib/unicode-test.f FOLD-OK? (lane G, commit nrplzpoq) checks folded lengths and that a second fold changes nothing, never the folded bytes, so a FOLD that lowers where it should fold (planted in unicode.f) passes it. Acceptance: the property compares FOLD's bytes with an independent per-scalar answer, and a lowering plant in FOLD fails it with the scalar in the report. Depends: none. Claim: unassigned.
