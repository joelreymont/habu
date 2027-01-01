---
title: "Follow references in a PDF stream's parameters"
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T18:59:38.211872+01:00"
closed-at: "2027-01-01T19:26:14.408871+01:00"
---

Problem: STREAM-SOURCE (src/lib/pdf.f) hands on /Filter and /DecodeParms as they are spelled, so a reference, whole or as an element, fails later with E-STREAM-FORM or E-SYNTAX; /Predictor and /EarlyChange, and an object stream's /Length, /N and /First, are read only when written in place. Acceptance: each is read as the value it stands for, with a case for each in test/pdf-indirect.f. Depends: none. Claim: unassigned.
