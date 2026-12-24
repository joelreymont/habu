---
title: Read an f32 natively
status: open
priority: 2
issue-type: task
created-at: "2026-12-24T21:33:20.719576+01:00"
---

Problem: src/lib/float32.f WIDEN (:46-62) converts an f32 to f64 in integer code; it is 16% of a Maki assembly edit (tim, weltbau pocketfold-report.md:54). Acceptance: an f32 read costs what the hardware conversion costs on every target, NaN behaviour as float32.f promises, measured before and after. Depends: none. Claim: unassigned.
