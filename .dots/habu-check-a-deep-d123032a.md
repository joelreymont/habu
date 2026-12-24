---
title: Check a deep quotation nest in linear time
status: open
priority: 2
issue-type: task
created-at: "2026-12-24T06:25:26.579398+01:00"
---

Problem: checking test/split-str-deep.f's QUOT-CALL nest still grows faster than linear: depth 512 to 1023 costs x4.2, 0.11 to 0.50 s. In a profile at k=1023, RENEW* takes 482 samples, FLOW-CLOSE 354, INFLOW-RAISE 228 and the flow saver's own searches 304 (src/core/checker.f). INFLOWS starts a new search over the inflows per call, and RENEW*'s copies of the own term at every depth make the flow graph quadratic. Any program near EFFECT-DEPTH-MAX pays it. Acceptance: the 1023-deep check costs about linear in depth (report k=128..1023); split-str's entry drops accordingly; checker tests pass on the second stage. Depends: none. Claim: unassigned.
