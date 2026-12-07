---
title: Reject a too-deep inferred effect by its depth, not as a cyclic term
status: open
priority: 2
issue-type: task
created-at: "2026-11-11T13:46:51.682181+02:00"
---

Problem: a type nested too deep ends the load instead of being rejected. In a package, `private CAST: W ( ^a -- ^^a )  8 BUFFER: B  : DEEP B W … W ;` with 9000 W dies with `checker: term walk too deep (cyclic term)`, exit 89, and tools/check.f reports E-VERIFIER-ENDED, exit 69; with 4000 W it is E-UNCHECKABLE "effect too deep to record (more than 2048 levels)". TWALK-DEEPER (src/core/checker.f:3540) stops at TWALK-MAX-DEPTH (:3529, 8192 levels) before CHECK-DEPTH-FITS (src/core/check-walk.f:1084) measures the effect, and takes any such depth for a cycle. Acceptance: the 9000-level body is rejected with E-UNCHECKABLE for its depth, at its place, exit 70, in the load and the check; a term that really is cyclic is still called cyclic; the first is a test. Depends: none. Claim: unassigned.
