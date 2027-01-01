---
title: Read linearized PDFs
status: closed
priority: 1
issue-type: task
created-at: "2027-01-01T13:07:27.300367+01:00"
closed-at: "2027-01-01T13:13:39.796967+01:00"
---

Problem: SECTIONS-IN (src/lib/pdf.f:579, the test at :596) requires each Prev to lie below the section that names it, to end a cycle; a linearized file's last startxref names the first page's section near the file's start, whose Prev is the main one near its end, so PDF:INDEX throws PDF:E-XREF-FORM for every one. Reproducer: qpdf --linearize on any PDF. Acceptance: PDF:INDEX reads linearized files with tables and with streams, newest section first, and a cycle of Prevs ends in an error. Depends: none. Claim: unassigned.
