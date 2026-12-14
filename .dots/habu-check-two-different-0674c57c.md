---
title: Check two different nested quotation types in linear time
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T22:20:01.837625+01:00"
---

Problem: pairing two nested quotation types built from different sources ([: ;] W^(n-1) [: ;] W^(n-1) W TK2, /tmp/lin-design/t/XK-{16,32,64}.f, W ( a -- [ a a -- ] )) costs depth squared: instructions less the empty program grow 9.8x from 16 to 64 levels, because each level's first pair of new sources is made and making it opens both origin chains. Path compression drops charges and later connections (unsound); a made pair between fresh copies of the two sources loses facts a chain link receives later. Acceptance: XK's instructions grow at most 5x from 16 to 64 levels; every verdict and message unchanged on the 9351 checker programs; and the line-C case in test/signature-nesting.f is enabled and passes. Depends: none.

Paused: Joel's interview answer 2026-12-12 put real-load costs first; resume when he says.
