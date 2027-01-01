---
title: "Read a PDF's null rotation and null form resources as absent"
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T19:10:37.816060+01:00"
closed-at: "2027-01-01T19:13:02.631897+01:00"
---

Problem: a page's /Rotate that refers to null reads as 0 and not as the rotation it inherits (PAGE-FIELD and NUMBER in src/lib/pdf.f and pdf-graphics.f), and a Form whose /Resources is null or refers to null does not fall back to the resources it is drawn with (OBJECT-CACHE and FORM-SPEC in src/lib/pdf-text.f). Found by reading. Acceptance: both read as if the member were not written, with a case for each in test/pdf-indirect.f that fails now. Depends: none. Claim: unassigned.
