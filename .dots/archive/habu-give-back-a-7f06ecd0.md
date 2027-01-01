---
title: "Give back a PDF's font handles with its arena"
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T13:07:27.441456+01:00"
closed-at: "2027-01-01T18:04:52.027506+01:00"
---

Problem: PDF-FONT's font handles are given back only by PDF-FONT:CLOSE (src/lib/pdf-font.f:725), not by the arena that owns the fonts, and CLOSE stops at the first throw: a second CLOSE starts at the same handle and the rest stay in FONT's list for the life of the process. Reproducers: three standard fonts with no Widths shown with SHOW+, then the arena released without CLOSE: three handles stay; the same with the first handle closed beforehand: CLOSE throws FONT:E-HANDLE each time and two stay. FONT:CLOSE throws only for a handle already closed, so no file is known to cause the second. Acceptance: each handle and its font program have an action in the owner's arena (ARENA:ALLOC-DISPOSE) that runs when it ends, every one running whatever another throws, and a caller without CLOSE leaks nothing. Depends: none. Claim: unassigned.
