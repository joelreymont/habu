---
title: Accept a callback first among equal quotations
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T08:15:17.543078+01:00"
---

Problem: with `TYPED-VARIABLE KV [ -- ]`, `TYPED-VARIABLE FL bool` and `: F ( [ a -- ] a a -- ) {: f x y :} FL @ if x else y then f execute ;`, `: T ( -- ) [: KV ! ;] [: ;] [: ;] F ;` is rejected at F ("callable row escape ... held row A would escape into B") on master, though the same with the callback after the two `[: ;]` loads: the two literals joined at `a` before the callback's pair seem to trip QUOT-PAIR's HOLD-ESCAPE? (unconfirmed). The same check gives the reason for the orders of dot 907ed849 that put the callback first. Acceptance: T loads in every order of F's arguments; a test/xt-effect-test.f case holds the callback-first order. Depends: none. Claim: unassigned.
