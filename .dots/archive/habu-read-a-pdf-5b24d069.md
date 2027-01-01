---
title: Read a PDF with bytes after its %%EOF
status: closed
priority: 1
issue-type: task
created-at: "2027-01-01T13:07:27.316429+01:00"
closed-at: "2027-01-01T13:12:38.083161+01:00"
---

Problem: TAIL-OFFSET (src/lib/pdf.f:261) takes only white space after the last %%EOF, so one byte more throws PDF:E-SYNTAX for the whole document. Reproducer: printf x >> any.pdf; pdftotext reads it. Acceptance: PDF:INDEX finds the last startxref and its %%EOF with other bytes after them. Depends: none. Claim: unassigned.
