---
title: Read a chain compression as no change in the checker
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T09:18:32.916497+01:00"
---

Problem: compression is meant to change only cost (src/core/checker.f COMPRESS? near :2089-2091), but T-COMPRESS (near :3221-3229) and R-COMPRESS trail tag-12/13 entries that FORALL-PRIOR? (near :7751-7757) reads as a new link made after the unify began: FORALL-PRIOR-STEP? (near :7760) then stops at that variable, so FORALL-INPUT-VAR* (near :7767-7782) can read a different term depending on whether an earlier walk had compressed the chain, and FORALL-OPEN-VALID? / FORALL-OPEN-CHECK / OPEN-UNWIND (near :7784-7803, :10099-10107) can reject a scope step on that; CF-MEET (near :30057) and LINK-BLOCKS (near :30202-30207) also read trail growth that compression alone causes. Acceptance: FORALL-PRIOR-STEP? follows the link a variable held when the unify began (the old value its first compression entry after that point saved), CF-MEET and LINK-BLOCKS test for a trail entry that is not a compression (tags 12, 13 and PLACES-COMPRESS's tag 9 class 2), with a test whose verdict depended on compression on master if one can be built (else the reason in the comment); the 9351 programs identical unless a difference is shown to be the fixed defect; the Zen load not slower. Depends: none.
