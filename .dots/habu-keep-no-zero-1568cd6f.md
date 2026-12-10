---
title: "Keep no zero headers in a plain word's effect records"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T19:58:21.931225+01:00"
---

Problem: in the Zen load USIGS holds 4,532 KB; ER.CTL, NONZERO and PASS are zero in words not made (671 KB) and PUSH nodes use 4 of their 10 cells (871 KB). Acceptance: a record holds only the cells its kind uses; USIGS owned resident on the Zen load falls by about those amounts, same output. Depends: none. Claim: unassigned.
