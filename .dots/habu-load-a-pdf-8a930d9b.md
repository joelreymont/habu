---
title: Load a PDF font whose text its encoding gives
status: open
priority: 2
issue-type: task
created-at: "2027-01-01T17:50:29.370561+01:00"
---

Problem: PDF-FONT's LOAD throws E-STREAM-FORM for a font without ToUnicode that is not embedded and not one of the standard fourteen, when its encoding is MacRoman or Standard, or only Differences, though ENCODED+ knows the text of each code. Acceptance: its text is read by that encoding; PDF-RENDER, which has no outlines for it, says so as now. Depends: none. Claim: unassigned.
