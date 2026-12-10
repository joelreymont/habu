---
title: Publish a word with a nested type in time linear in it
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T03:23:52.412878+01:00"
---

Problem: an unsigned word returning a type that reuses one quotation term at every level is published in time that grows per path: `: W ( a -- [ a a -- ] ) drop [: 2drop ;] ;  : Z [: ;] W W W W W W W W W W W W W W ;` still doubles per W past 16: verify-only checks of Z with 12, 14, 16, 18 and 20 W take 0.16, 0.15, 0.17, 0.26 and 0.63 s once QREND and E-COPY* walk a shared quotation once, and a caller, `: Y ( -- ) Z drop ;`, takes 0.26 s at 12 W, 1.87 s at 14 and over 30 s at 20; the cause of the rest is not known. Acceptance: Z's and Y's check times grow linearly with the count of W; every answer unchanged. Depends: none. Claim: unassigned.
