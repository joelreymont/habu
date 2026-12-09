---
title: "Reject a callback binder in a generates: declaration"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T01:16:45.840363+01:00"
---

Problem: `generates: MK ( forall<p,[ a -- ]> -- )` is accepted where it is written, `MK X` then loads with rc 0, and tools/check.f rejects X. A made word may not bind a callback scope (USIG-ADD-AS, src/core/checker.f), and a does> clause's signature is rejected where it is written (CLAUSE-START, src/core/check-walk.f). Acceptance: the generates: declaration is E-BAD-SIGNATURE at the binder, by load and check alike, with one record. Depends: none. Claim: unassigned.
