---
title: "Resolve a call's base and a taken row once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T04:02:32.438876+01:00"
---

Problem: EFF-APPLY's `din ROW-TAIL` resolves the call's base and RUN-INPUTS then walks din again and resolves the base at the bottom (R-UNSTALE, 246k repeats, about 2.5M instructions on the Zen load), and U-ROW resolves both sides before ROW-TAKE resolves t again (about 162k repeats) (src/core/checker.f; change nnrmxytu's measurement). Acceptance: RUN-INPUTS takes the base EFF-APPLY resolved as its stop node (its three callers adapted) and ROW-TAKE the side U-ROW resolved; the 9351 programs identical; the Zen load's instructions lower. Depends: none.
