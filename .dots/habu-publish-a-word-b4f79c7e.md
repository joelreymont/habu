---
title: Publish a word with a nested type in time linear in it
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T03:23:52.412878+01:00"
---

Problem: an unsigned word returning a type that reuses one quotation term at every level is published in time that grows per path: `: W ( a -- [ a a -- ] ) drop [: 2drop ;] ;  : Z [: ;] W W W W W W W W W W W W W W ;` takes 5.37 s at master 2ea0502e. REC-SIG reads RQM through QREND (src/core/render.f), whose quotation arm walks a shared term once per path, and RPOS-NAMED? then scans every pair that walk recorded; E-COPY*'s quotation arm (src/core/checker.f) stores the effect once per path where its param arm keeps its first copy. Acceptance: Z's check time grows linearly with the count of W; every answer unchanged. Depends: none. Claim: unassigned.
