---
title: "Name FSM:DEFINE's products to the check"
status: closed
priority: 2
issue-type: task
created-at: "2026-11-30T08:28:04.085522+01:00"
closed-at: "2027-01-01T21:18:04.785368+01:00"
---

Problem: a top-level FSM:DEFINE marks its whole wordlist as holding unseen products (src/core/checker.f CHECKER-VERIFY-RENDERS :18905, CHECKER-UNSEEN-MARK :16593), so every later undefined bare name in that package defers to the run under --verify-only (kiba: 8 of its 9 unknown-name deferrals are FSM:DEFINE products, and a misspelt word would defer too), though FSM:DEFINE defines only names built from its NAME operand (src/lib/fsm.f:231-238). Acceptance: --verify-only knows FSM:DEFINE's products by name, defers no other undefined word after it, and rejects a misspelt one. Depends: none. Claim: unassigned.

Design (Fable, 2026-12-20): docs/design.md:32-36 and :54-56 settle that the verifier is replaced by `hb --check`, the load itself, and is never extended; so this is an acceptance case of habu-check-src-through-1198f4ed, not a verifier patch. Under `hb --check`, /tmp/fable-check-probe's reproducer and test/fixtures/fsm/wrong-effect.f, undefined-action.f and unknown-states.f exit 70 (E-MISMATCH, E-UNDEFINED, E-UNKNOWN-SIGNATURE-TYPE), where --verify-only exits 0 with a deferral.
