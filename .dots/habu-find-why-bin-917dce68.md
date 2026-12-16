---
title: Find why bin/hb from 12-15 builds a crashing candidate
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T00:38:54.751185+01:00"
---

Problem: a Maki lane (turnswithin, 2026-12-17) found the root checkout's bin/hb (2026-12-15) builds from c330f2c7 a candidate that crashes with E-MEMORY-FAULT, in VFY-IN! under 'check --verify-only' and in NAME-OUT during its own build, where the installed engine (~/.local/bin/hb) builds a working one from the same source. Reproducer: at c330f2c7, 'bin/hb --load tools/hb-build.f -- --engine -o <tmp>/hb', then '<tmp>/hb --load tools/check.f -- --verify-only src/lib/bspline.f'. Acceptance: the cause found (a stale bin/hb the bootstrap rule should have refreshed, or a build that depends on the building engine), fixed at it, and the root bin/hb builds a working candidate. Depends: none. Claim: unassigned.
