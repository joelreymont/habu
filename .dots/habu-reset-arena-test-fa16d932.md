---
title: "Reset arena-test's ids per walk"
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:48:38.344270+01:00"
---

Problem: src/lib/arena-test.f START-WALK never resets NEXT-ID and NEXT-TAG, so a property case's ids depend on the cases run before it and a reduced case does not replay alone. Acceptance: each walk starts its ids at their first value; the arena property passes and a planted defect reduces to the same smallest case run alone or after others. Depends: none. Claim: unassigned.
