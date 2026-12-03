---
title: "Measure FMATH against .NET's Math"
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T19:29:04.945503+01:00"
---

Problem: FMATH's SIN and COS (fdlibm), ACOS (fdlibm), FEXP, FLN and FPOW (approximations) may answer other bits than .NET's Math.Sin, Cos, Acos, Exp, Log and Pow, which swai's ported code must match. Acceptance: for each word, the share of inputs (random over each word's range, plus edge cases) where its bits differ from .NET on pulsar and from the correctly rounded value, measured; each word that differs gets its own dot. Depends: none. Claim: unassigned.
