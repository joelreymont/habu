---
title: Run the linker tests on every host
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T08:12:59.127652+01:00"
---

Problem: test/gate-arm-cases.f, loaded only on an arm64 host (test/gate-stdlib-cases.f:177), holds prop, arm64-place, arm64-link-run, arm64-link-data and file-objects, which pass on x86-64 as they are, so x86-64 never runs its stripped-program, warm-build and checker-soundness tests. Acceptance: the x86-64 suite runs and passes them; only tests of arm64 machine code stay arm64-only. Depends: none. Claim: unassigned.
