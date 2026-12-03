---
title: check.f misses top-level stack rejections
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T21:59:07.999322+01:00"
---

Problem: tools/check.f --verify-only answers rc 0 for top-level code --load rejects by its top-level stack: s" ab" 2drop and s" ab" nip (E-LAYOUT-VALUE), s" ab" drop drop (E-INPUT-UNDERFLOW), each rc 70 under --load (master f1f3f277 engine, gen 2). --verify-only stops before the run stage (tools/check-core.f:1112) and its pre-pass (src/habu/verify-source.f SCAN-TOP, TOP-TOKEN) resolves top-level names without a stack, so CHECKER-TOP-WORD and TOP-LAYOUT-REJECT (src/core/check-walk.f) are never reached; check-verify-core.f's header claims it answers what --load would reject. Acceptance: --verify-only rejects each case with --load's code and text, and agrees with --load on every top-level stack rejection a test lists. Depends: none. Claim: unassigned.
