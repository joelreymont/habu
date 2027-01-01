---
title: Follow references inside PDF values
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T14:58:08.255827+01:00"
closed-at: "2027-01-01T19:09:31.665465+01:00"
---

Problem: a PDF value may be a reference anywhere, and these read only the value written in place: elements of arrays (/Widths, /W, /Decode, a box, a matrix), /Filter and /DecodeParms as STREAM-SOURCE hands them on (src/lib/pdf.f, E-FILTER or E-SYNTAX later), /Predictor and /EarlyChange, and an object stream's /Length, /N and /First. /Resources, /MediaBox and /CropBox that refer to null are not taken as absent, and /Annots that is null or an empty array is refused (src/lib/pdf-render.f). Acceptance: each is read as the value it stands for, null as absent, with a case for each in test/pdf-indirect.f. Depends: none. Claim: unassigned.
