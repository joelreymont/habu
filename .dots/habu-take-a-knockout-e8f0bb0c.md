---
title: Take a knockout state inside a text object
status: open
priority: 2
issue-type: task
created-at: "2027-01-01T14:58:08.293797+01:00"
---

Problem: the gs operator with an external graphics state holding /TK true throws E-SYNTAX between BT and ET (src/lib/pdf-text.f), where PDF allows gs. Acceptance: a page with BT /G gs (A) Tj ET, G holding /TK true, renders as the same page with gs before BT. Depends: none. Claim: unassigned.
