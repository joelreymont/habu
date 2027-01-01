---
title: Report an unknown PDF operator
status: open
priority: 3
issue-type: task
created-at: "2027-01-01T13:07:27.410305+01:00"
---

Problem: an operator the text visitors do not know is dropped (OP and STREAMED-OP, src/lib/pdf-text.f:480, :658): only a caller whose check callback knows every operator of the format can tell a damaged page from a whole one. ISO 32000-1 7.8.2, Table 32, has a reader ignore one only between BX and EX. PDF-RENDER:CHECK (src/lib/pdf-render.f:302) rejects every one, and BX itself. Reproducer: the contents '1 2 zz BT /F1 10 Tf 1 0 0 1 20 100 Tm (ABC) Tj ET' read as a clean page. A page here is a PDF of one page: catalog 1, Pages 2, Page 3 with its Resources, Contents 4, font 5 (Type1 Helvetica, WinAnsiEncoding, FirstChar 65, LastChar 67, Widths [500 600 700]). Acceptance: an unknown operator outside BX and EX reaches the caller as unknown, and one inside is ignored by the text visitors and by PDF-RENDER. Depends: none. Claim: unassigned.
