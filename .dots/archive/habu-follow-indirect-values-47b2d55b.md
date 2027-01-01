---
title: Follow indirect values in PDF dictionaries
status: closed
priority: 1
issue-type: task
created-at: "2027-01-01T13:07:27.394253+01:00"
closed-at: "2027-01-01T13:26:32.100815+01:00"
---

Problem: any dictionary value may be an indirect reference, but PAGE-FIELD and LOAD-NODE (src/lib/pdf.f:772, :794) read /Kids, /Count and /Type, CATALOG-FIELD (:760) /Type, and METRICS!, WIDTHS, CID-WIDTHS, SIMPLE-FILE! and LOAD (src/lib/pdf-font.f:167, :178, :215, :363, :399) /Ascent, /Descent, /FirstChar, /LastChar, /MissingWidth, /DW, /Flags, /Subtype and /BaseFont and OBJECT-CACHE (src/lib/pdf-text.f:400) /Subtype only when written in place, and throw or misread them otherwise. Reproducers: /Kids 6 0 R with 6 [3 0 R]; /Count 6 0 R with 6 1; /Type 6 0 R with 6 /Pages; /FirstChar 6 0 R with 6 65; a FontDescriptor with /Ascent 6 0 R and 6 700. A page here is a PDF of one page: catalog 1, Pages 2, Page 3 with its Resources, Contents 4, font 5 (Type1 Helvetica, WinAnsiEncoding, FirstChar 65, LastChar 67, Widths [500 600 700]). Acceptance: each page reads, MEMBER's callers getting a resolved value from one word, and a cycle of references ends in an error. Depends: none. Claim: unassigned.
