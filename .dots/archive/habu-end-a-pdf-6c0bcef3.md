---
title: End a PDF read at a dictionary cut short
status: closed
priority: 1
issue-type: task
created-at: "2027-01-01T13:07:27.207649+01:00"
closed-at: "2027-01-01T13:12:03.644241+01:00"
---

Problem: PARAMS (src/lib/pdf.f:429) reads the keys of a cross-reference stream's DecodeParms until >> and never tests for the end of the source, where TOKEN answers an empty token for ever, so PDF:INDEX never returns. Reproducer, the whole file: printf '%%PDF-1.5\n1 0 obj\n<< /Type /XRef /DecodeParms <<\nstartxref\n9\n%%%%EOF\n'. DICTIONARY (src/lib/pdf.f:465) and DICT-EACH (:367) test the key. Acceptance: PDF:INDEX throws PDF:E-SYNTAX for that file, and every loop in the PDF readers that reads to a closing token ends at the end of its source. Depends: none. Claim: unassigned.
