---
title: Copy a record by its cells
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T01:37:46.198202+01:00"
---

Problem: a whole-record copy (x @ c !) of a structure moves it field by field, so a narrow field sharing a cell costs its own load and store: one u16 field added to the SPARQL item record costs about 7 instructions per item copy, uni240 +3,360 (/home/joel/carl-briefs/zen-load/fetch5a-report.txt). Acceptance: a record copy costs by the cells it spans, not its fields; the u16 item field's copy cost on uni240 is 0; layout and stored bytes unchanged. Depends: none. Claim: unassigned.
