---
title: Read PDF pages whose q and Q do not balance
status: closed
priority: 1
issue-type: task
created-at: "2027-01-01T13:07:27.378298+01:00"
closed-at: "2027-01-01T15:42:35.709143+01:00"
---

Problem: RESTORE (src/lib/pdf-text.f:192) throws at a Q with nothing saved, and CHECK-END (:235) at a page or Form that ends with a q, a BT or a path open, so the page is lost after its text was read; OBJECT-SPEC (:426) throws at Do between BT and ET. Reproducers, as contents: 'q BT /F1 10 Tf 1 0 0 1 20 100 Tm (ABC) Tj ET'; 'BT /F1 10 Tf 1 0 0 1 20 100 Tm (ABC) Tj ET Q'; 'BT /F1 10 Tf 1 0 0 1 20 100 Tm (ABC) Tj ET 0 0 m'; 'BT /F1 10 Tf (AB) Tj /I Do (C) Tj ET'. pdftotext reads ABC from each. A page here is a PDF of one page: catalog 1, Pages 2, Page 3 with its Resources, Contents 4, font 5 (Type1 Helvetica, WinAnsiEncoding, FirstChar 65, LastChar 67, Widths [500 600 700]). Acceptance: each page's text and paint are read as every viewer shows them, a Q with nothing saved changing nothing and what is open at the end of a page or Form closed there; a Form's q and Q never reach its caller's states; PDF-RENDER draws each. Depends: none. Claim: unassigned.
