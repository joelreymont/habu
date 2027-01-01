---
title: Go on past a code a PDF font does not map
status: closed
priority: 1
issue-type: task
created-at: "2027-01-01T13:07:27.362047+01:00"
closed-at: "2027-01-01T15:30:26.580310+01:00"
---

Problem: PDF-CMAP:NEXT (src/lib/pdf-cmap.f:179) throws PDF:E-REFERENCE for a code ToUnicode lacks, and GLYPH (src/lib/pdf-font.f:757) for a simple font's code with no character, so one such glyph ends the page though its width and place are known. Reproducer: the page's font with a ToUnicode of codespace <00><FF> and bfchar <41><0041> <42><0042>, contents 'BT /F1 10 Tf 1 0 0 1 20 100 Tm (ABC) Tj ET': AB, then the error; pdftotext reads ABC. A page here is a PDF of one page: catalog 1, Pages 2, Page 3 with its Resources, Contents 4, font 5 (Type1 Helvetica, WinAnsiEncoding, FirstChar 65, LastChar 67, Widths [500 600 700]). Acceptance: GLYPHS-EACH and SHOW+ go on, such a glyph reaching the caller with its place and width and the empty string for its text, never a guessed character; a code the font's encoding gives takes that. Depends: none. Claim: unassigned.
