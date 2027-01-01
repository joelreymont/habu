---
title: Say what a PDF reader rejected
status: open
priority: 2
issue-type: task
created-at: "2027-01-01T13:07:27.425735+01:00"
---

Problem: the readers have five codes, -9485 to -9489, the whole block (src/lib/error.f:318), so they throw them for causes their texts deny. 'PDF indirect object does not match its cross reference' (E-REFERENCE) for a code ToUnicode lacks (src/lib/pdf-cmap.f:192), a resource name not in Resources (src/lib/pdf-text.f:232, :323, :408), a Form that paints itself (:434) and a font not resolved (src/lib/pdf-font.f:442); 'unsupported PDF stream filter or parameters' (E-STREAM-FORM) for a colour operator, a shading, a graphics state, a font's type or encoding, an image in TEXT-EACH (src/lib/pdf-text.f:512, :255, :539, src/lib/pdf-font.f:407); 'invalid PDF object syntax' (E-SYNTAX) for a q left open and bytes after %%EOF (src/lib/pdf-text.f:236, src/lib/pdf.f:267); 'unsupported PDF cross-reference form' (E-XREF-FORM) for an object stream (src/lib/pdf.f:665). Acceptance: each cause has a code whose text is true of it, in a block with room (-10420..-10429 is free on this revision), and the rejection names the operator, key or font. Depends: none. Claim: unassigned.
