---
title: "Profile inclusive counts exceed a word's callees"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T03:32:12.472046+01:00"
---

Problem: in tools/build-profile.f reports of a cold engine build, LINKER:CHECK-EARLIER's inclusive count is far above its self count plus its callees' inclusive counts: on master 1819 inclusive, 74 self, REC-CHANGED? 896 (its only listed callee besides OLD-RECS-N 1); with the store-check lane 1196 inclusive, 0 self, DIFF-RECS! 329. Inclusive counts come from caller frames the sampler finds on the machine stack (src/habu/profiler.f, ARN-FRAMES, ARN-WALK). Shares measured by inclusive count decide performance work (the store check's 5 percent bar of a cold engine build), so they must be the real call stack's. Acceptance: the cause of the excess named with evidence and fixed at its layer, so a word's inclusive count is the samples taken while it was live on the stack. Depends: none. Claim: unassigned.
