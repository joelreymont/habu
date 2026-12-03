---
title: Turn a bool into a number without a branch
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T23:25:16.739159+01:00"
---

Problem: src/lib/prelude.f:12 bool>n is 'if -1 else 0 then', a far call with a data-dependent branch in every one of its 77 callers (FMATH:ATAN2's '> bool>n negate' among them). Acceptance: bool>n answers -1 for any nonzero bool and 0 for zero, emits no branch and no call at its callers on arm64 and x86-64 tier 0, and the existing prelude callers' tests pass. Depends: none. Claim: unassigned.
