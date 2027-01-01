---
title: "Draw a PDF's Symbol and MacRoman codes as viewers do"
status: open
priority: 2
issue-type: task
created-at: "2027-01-01T18:25:36.227913+01:00"
---

Problem: two codes of the standard fonts differ from what poppler and pdf.js draw. Code 80 of Symbol draws an apple, since PDF-FONT's ANSI-GID looks the raw code up in the URW font's own cmap, where the viewers draw nothing; code AD under MacRomanEncoding shows nothing (ISO 32000-1 Annex D names none), where both draw notequal. Acceptance: Symbol and ZapfDingbats codes go through their own encodings' names and not the font file's cmap, and AD of MacRoman draws as the viewers draw it, its text with it. Depends: none. Claim: unassigned.
