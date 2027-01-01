---
title: Write the PDF pause once
status: open
priority: 2
issue-type: task
created-at: "2027-01-01T14:58:08.275026+01:00"
---

Problem: the test that pauses a long loop once in 16384 turns is PDF:PAUSE-AT, private in src/lib/pdf.f, and is written out again in pdf-cmap.f, pdf-font.f and pdf-text.f. Acceptance: one word, used by all four files, with no new public name. Depends: none. Claim: unassigned.
