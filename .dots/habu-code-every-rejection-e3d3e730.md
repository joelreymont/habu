---
title: Code every rejection CHECK-NO-BORROW makes
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:58:49.758717+01:00"
---

Problem: src/core/checker.f CHECK-NO-BORROW's data-base arm (`SGDBASE @ ROW-BORROWED? IF 0 OK ! THEN`) rejects with no code, so a definition that binds the sealed base with no counted read ends in render's die ("a rejection with no code", exit 89) instead of a diagnostic; its return-base arm sets RSBAD 2. Acceptance: the arm sets the underflow code at the token that bound the base, so no path through it renders without a code; a test reaches it (or, if no program can, the arm states the invariant the checker keeps). Depends: none. Claim: unassigned.
