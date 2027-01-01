---
title: Read PDF text past paint it does not draw
status: open
priority: 1
issue-type: task
created-at: "2027-01-01T13:07:27.331175+01:00"
---

Problem: the text visitors reject a page for paint that changes no text. STREAMED-OP and OP throw at CS cs SC SCN sc scn sh (UNSUPPORTED?, src/lib/pdf-text.f:468); EXT-MEMBER (:281) throws at a graphics state with /SA true, /OP or /op true, /OPM 1, /SMask, /BM /Multiply or any key it does not know, and at /Font, which does set text; TEXT-EACH and PAGE-EACH (:541, :538) throw at any image, though their comment promises text. Reproducers, as contents before 'BT /F1 10 Tf 1 0 0 1 20 100 Tm (ABC) Tj ET': '/G gs' with each such dictionary, '/DeviceRGB cs 1 0 0 sc', '/S sh', '/I Do' for an image through TEXT-EACH. pdftotext reads ABC from each. A page here is a PDF of one page: catalog 1, Pages 2, Page 3 with its Resources, Contents 4, font 5 (Type1 Helvetica, WinAnsiEncoding, FirstChar 65, LastChar 67, Widths [500 600 700]). Acceptance: a caller that wants text gets ABC from each, gs /Font sets the font, and PDF-RENDER still rejects what it cannot draw. Depends: none. Claim: unassigned.
