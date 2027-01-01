---
title: "Bind a PDF page's fonts in one pass"
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T13:07:27.284816+01:00"
closed-at: "2027-01-01T13:30:56.265386+01:00"
---

Problem: ADD (src/lib/pdf-font.f:110) compares each font name with every one before it, RESOLVE (:428) walks them for each Tf, and ENSURE (:120) keeps the bindings of one Font dictionary only, so a page and a Form that take turns bind all of theirs again each time. Reproducer: a /Font dictionary of 40000 names for one font with one Tf takes 6 s and twice the names four times as long; a page and a Form of 4000 names each, '/X Do BT /F1 10 Tf ET' 200 times, 26 s. Acceptance: binding grows with the names, a Tf does not, a scope returned to is not bound again, and a name given twice is still rejected. Depends: none. Claim: unassigned.
