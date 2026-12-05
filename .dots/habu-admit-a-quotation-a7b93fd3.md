---
title: Give a rejected word's callers no false error
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T20:59:19.661884+01:00"
---

Problem: a definition rejected in a multi-error load is recorded for its callers with its type variables left ANY (src/core/check-walk.f:651 derives kinds only for a body left at a token), so a caller binding t to a wide type where t appears only under ^ gets a second, false E-MISMATCH "`t` in `W`'s effect is one cell" after the body's own diagnostic. Acceptance: the caller gets no second error; a load-reject-diag case with a two-cell t passes and fails before the fix. Depends: none. Claim: unassigned.
