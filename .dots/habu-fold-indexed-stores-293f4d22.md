---
title: Fold indexed stores and loads and tag shifts in T0
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T13:55:53.068805+01:00"
---

Problem: T0 still emits add a,x,y then str s,[a] where str s,[x,y] would do, about 25.7M instructions (0.15%) of the Zen load by sampling; folding it needs to know a is not read after the store, which only the t0.f front end knows; `p i cells + @` keeps lsl then ldr [x10,x9] where ldr [p,i,lsl #3] would do, because the shift is on the add's source vreg, which the same front-end death signal settles; and dup TAG cells emits and then lsl where one ubfiz does (found by the T0 fold lane, /tmp/jb-t0fold). Settled: the front end passes the address's death to the backends through an internal op (an EMIT-STORE-LAST the arm64 backend folds and the x64 and wasm backends fill with their plain store); nothing public changes. Acceptance: the three folds on arm64, the Zen load's instructions falling, stage 3 = stage 4, every program unchanged on the 9351, the full suite passing. Depends: none.
