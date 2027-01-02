---
title: Find what bounds the control-flow stack
status: closed
priority: 2
issue-type: task
created-at: "2026-12-22T20:07:31.329785+01:00"
closed-at: "2027-01-02T07:31:44.393539+01:00"
---

Problem: the control-flow stack's $1000 bytes inside DICT-SIZE (src/habu/layout.f:86, CFSTK-OFF :159) bound how deep control structures nest, and the census found no overflow check (/tmp/jerry-bugs/caps-A.md, 2026-12-22): nesting past it may write over the next band. Acceptance: the check that stops it is named with a test that nests past it and is rejected, or one is added; a rejection, never a write past the band. Depends: none. Claim: unassigned.
