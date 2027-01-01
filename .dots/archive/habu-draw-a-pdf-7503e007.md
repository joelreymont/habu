---
title: Draw a PDF page past a glyph without an outline
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T17:50:29.345659+01:00"
closed-at: "2027-01-01T18:01:20.206449+01:00"
---

Problem: PDF-RENDER ends a page with E-STREAM-FORM at a glyph its font has no outline for, as /Differences [65 /g17] in Helvetica, though the text visitors read past it. Acceptance: what poppler and pdf.js draw for such a code (nothing, or the font's .notdef) is found first and the page is drawn so, the glyph's width kept. Depends: none. Claim: unassigned.
