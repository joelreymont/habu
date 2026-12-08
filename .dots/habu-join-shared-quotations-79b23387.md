---
title: Join shared quotations in time linear in the terms
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T08:03:01.701814+01:00"
---

Problem: checking `TYPED-VARIABLE FL bool` with locals a0 .. aN, a0 `[: ;]` and each a(k) `[: a(k-1) a(k-1) ;]`, then `FL @ if [: aN aN ;] else [: aN aN ;] then drop`, takes time exponential in N on master: 0.14 s user at N=16, 0.92 s at N=19 (after the join copy commit twznmouq, 0.73 s and 5.39 s): the join walks each shared quotation once per path to it. Acceptance: the checking time of that program grows no faster than linearly in N up to N=30; the join, unify and pairing over a term met again reuse the first visit. Depends: twznmouq on master. Claim: unassigned.
