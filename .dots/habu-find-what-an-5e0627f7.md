---
title: Find what an empty stack still costs a body
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T16:51:35.855866+01:00"
---

Problem: on master 7bc262cd, after row variables bind the younger to the older and an empty stack makes no chain walks, a body over an empty data stack (syn-0, 1996 tokens) still costs 217,032 user instructions more than one over two values (syn-2, 2000 tokens): 68,213,474 against 67,996,442 (/tmp/jb-pertok/gen/gen.sh makes both). Acceptance: the cause shown with exact counts per word; fixed at its cause if the work is not needed, with every verdict and message unchanged on the 9351 programs and the Zen load not above master, else a comment at the cause says why. Depends: none.
