---
title: "Drop set-check's unreached disarm path"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-23T21:15:01.477205+01:00"
closed-at: "2026-12-23T21:17:46.214503+01:00"
---

Problem: set-check is private (src/habu/prims.f:643) and its one caller, src/core/check-hook.f:888, passes a real hook, so the disarm-and-park path of `0 set-check` and its SUSP-HOOK pair (src/habu/habu1.f:3697-3725, src/habu/kernel-x64.f:2494-2521, layout.f:768-775, data-claims.f:112) is never reached (found by the x86-64 test port). Acceptance: set-check only installs a hook inside the window; the pair, its claim and the comments citing `0 set-check` are gone; both engines build and the suites pass. Depends: none. Claim: unassigned.
