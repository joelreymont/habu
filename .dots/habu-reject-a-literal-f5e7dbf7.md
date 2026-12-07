---
title: Reject a literal constant too wide for its use
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T17:28:27.937011+01:00"
---

Problem: `300 constant K` passes K where a u8 is taken, while the literal 300 there is rejected: a constant publishes its value's type n, and the use converts n to a narrower type without reading the value, which the checker has (src/core/check-walk.f, the literal's own width check). Acceptance: a use of a constant whose stated value does not fit the narrower type it meets is rejected with the literal's record by the load, and so by the check once it is the load (habu-check-src-through-1198f4ed); one that fits is accepted. Depends: none. Claim: unassigned.
