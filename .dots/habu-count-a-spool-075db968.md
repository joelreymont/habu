---
title: "Count a spool's file in its arena's limit"
status: open
priority: 2
issue-type: task
created-at: "2027-01-01T13:07:27.253243+01:00"
---

Problem: SPOOL:MAP and SPOOL:APPEND (src/lib/spool.f:45, :83) write a temporary file of any size and count none of it in the arena that owns it, so ARENA:LIMIT! does not hold for it. In the PDF readers: an object stream (DECODING, src/lib/pdf.f:642), a font program (FONT-BYTES, src/lib/pdf-font.f:603), the streamed operands of one operator (RECORD, src/lib/pdf-content.f:205, 10 bytes of header a token). Reproducer: an ObjStm with /N 1 whose header is '1 0 ' and 3 billion spaces, 2.9 MB of Flate, holding the catalog: PDF:PAGES-EACH writes 3 GB to TMPDIR under a limit of 64 MB and succeeds. Acceptance: a spool's bytes count in its arena's PEAK and LIMIT until they are given back, and that file throws ARENA:E-LIMIT. Depends: none. Claim: unassigned.
