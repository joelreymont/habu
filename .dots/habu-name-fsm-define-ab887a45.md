---
title: "Name FSM:DEFINE's products to the check"
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T08:28:04.085522+01:00"
---

Problem: a top-level FSM:DEFINE marks its whole wordlist as holding unseen products (src/core/checker.f CHECKER-VERIFY-RENDERS :18905, CHECKER-UNSEEN-MARK :16593), so every later undefined bare name in that package defers to the run under --verify-only (kiba: 8 of its 9 unknown-name deferrals are FSM:DEFINE products, and a misspelt word would defer too), though FSM:DEFINE defines only names built from its NAME operand (src/lib/fsm.f:231-238). Acceptance: --verify-only knows FSM:DEFINE's products by name, defers no other undefined word after it, and rejects a misspelt one. Depends: none. Claim: unassigned.
