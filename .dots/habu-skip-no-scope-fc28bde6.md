---
title: "Skip NO-SCOPE?'s view checks where their answer is not used"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T03:40:04.628668+01:00"
---

Problem: NO-SCOPE?* (src/core/checker.f near :4855) runs both READ-VIEW? and MUT-VIEW?, each through T-UNSTALE, on every node that is not a variable, even when `held` makes their answer irrelevant (found while cutting the deep-nesting stack's cost, dot habu-check-a-stored-dd1c8c59); NO-SCOPE?* runs about 541,600 times on the Zen load. Acceptance: the view checks run only where their answer decides the walk, with the reason from the code; every verdict and message unchanged on the 9351 programs; the Zen load's instructions and cycles lower than master's. Depends: none.
