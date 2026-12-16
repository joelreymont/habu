---
title: "Bind a definition's locals without a second unify"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T19:18:05.238191+01:00"
---

Problem: LOC-BIND (src/core/checker.f) costs about 20,600 instructions a call (3.8% of the Zen load, 27,589 calls; master d668a98a): after the step, LOC-SCALAR-FIT? unifies each local a second time (39,703 unifies, 379 bind anything; 0.64%), and LOC-DECL-FROM's row (decl) is built every call but read only when the bind fails (never, on that load). Acceptance: each local is unified once, and the failure-only row costs nothing on success, its verdicts and messages unchanged on the 9351 programs; the Zen load's instructions lower. Depends: none.
