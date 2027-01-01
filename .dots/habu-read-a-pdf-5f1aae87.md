---
title: "Read a PDF Form's dictionary once"
status: open
priority: 2
issue-type: task
created-at: "2027-01-01T14:58:08.266808+01:00"
---

Problem: PDF:STREAM-SOURCE (src/lib/pdf.f) reads a Form's whole dictionary again at every Do that paints it, so a page that paints one Form with a large dictionary N times does N times its length of work. Acceptance: the instructions of N paintings of one Form grow with N and not with N times its dictionary. Depends: none. Claim: unassigned.
