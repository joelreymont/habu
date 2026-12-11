---
title: "Keep a run input's fact flowing through W's twins"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T22:42:38.421765+01:00"
---

Problem: /tmp/jb-linear2/probes/e4.f (`: Z ( -- ) [: RUNR ;] dup W TKA KT ! ;`, RUNR ( [ -- renders ] -- ) execute, W ( a -- [ a a -- ] ), TKA ( a [ a a -- ] -- a ), KT a TYPED-VARIABLE [ [ -- ] -- ]) is rejected E-MISMATCH with found [ [ -- ] -- renders ]: the quotation's renders, which flows from its run input, stays after the input is narrowed to [ -- ]. e1.f, the same literal paired with its copy through DUPQ 2dup P2, is accepted. Both master and the linear-pairing candidate. Acceptance: e4 accepted, its cause fixed where it lies; every escape the checker rejects stays rejected (checker-soundness suite); the 9351 checker programs keep their verdicts, any message difference shown true. Depends: none.
