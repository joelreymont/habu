---
title: "Raise an instance's scope marks through the trail"
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T11:28:25.724838+01:00"
---

Problem: VREC-INST and E-INST-FROM (src/core/checker.f, find by name) set a variable's scope mark to NS-KEPT with NSCOPE!, outside the trail, while every other mark write goes through NSCOPE-RAISE-TO or NLINEAR-RAISE (commit f8102e9f moved their NLINEAR! writes onto the trail): an undo past such a write leaves the variable marked NS-KEPT, stricter than before, unless the variable was minted after every trail mark that can undo it (found by the rebind lane). Acceptance: each NSCOPE! that writes a variable an undo can reach goes through the trail and only raises, or the code shows the variable is minted after every mark that can undo it and the comment says so; every verdict and message unchanged on the 9351 programs; the Zen load not above master by more than 0.1%; the nine suites pass. Depends: none.
