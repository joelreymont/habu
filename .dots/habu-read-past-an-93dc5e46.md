---
title: Read past an inline image in PDF contents
status: open
priority: 1
issue-type: task
created-at: "2027-01-01T13:07:27.347051+01:00"
---

Problem: OPERATOR and STREAM-OP (src/lib/pdf-content.f:64, :218) throw PDF:E-STREAM-FORM at BI, and the lexer has no way to pass an image's bytes, so a page with an inline image gives no text after it and cannot be drawn. Reproducer: the contents 'BI /W 1 /H 1 /BPC 8 /CS /G ID A EI BT /F1 10 Tf 1 0 0 1 20 100 Tm (ABC) Tj ET'. A page here is a PDF of one page: catalog 1, Pages 2, Page 3 with its Resources, Contents 4, font 5 (Type1 Helvetica, WinAnsiEncoding, FirstChar 65, LastChar 67, Widths [500 600 700]). Acceptance: the text is read, an image whose bytes hold EI, ( or << does not end early, and its dictionary, bytes and filter reach the images callback. Depends: none. Claim: unassigned.
