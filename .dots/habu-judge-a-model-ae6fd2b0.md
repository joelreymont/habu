---
title: "Judge a model call's held 0 statically"
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T21:31:31.191634+01:00"
---

Problem: src/lib/net/model.f passes a literal 0 held ms to UNBEGUN-RECORD (CANCEL-RECORD :5787, FAULT-RECORD :5793) and LAND-STOPPED (LAND-CANCELLED :6033), and check.f leaves those three definitions to the run (W-CHECK-DEFERRED: only the run can tell whether the callee divides by or throws its 0); the installed tree 61898d4c judged them, so Tender's tenderd/entry.f is checked less. Acceptance: check.f --verify-only over Tender tenderd/entry.f reports no W-CHECK-DEFERRED at those three sites, with no runtime check added. Depends: none. Claim: unassigned.
