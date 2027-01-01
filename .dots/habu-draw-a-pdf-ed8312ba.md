---
title: Draw a PDF page past a code with no CharProc
status: open
priority: 2
issue-type: task
created-at: "2027-01-01T18:25:36.248766+01:00"
---

Problem: a code of a Type 3 font that its Encoding names no CharProc for throws E-STREAM-FORM in PDF-FONT's TYPE3-GLYPH and ends the page (read from the code; no page was drawn). Acceptance: what poppler and pdf.js draw is found first (nothing, with the code's width), and the page goes on so. Depends: none. Claim: unassigned.
