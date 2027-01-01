---
title: Reject a misaligned pointer field in check.f
status: closed
priority: 2
issue-type: task
created-at: "2026-12-21T00:50:35.234350+01:00"
closed-at: "2027-01-01T21:18:04.696253+01:00"
---

Problem: a CFIELD: followed by PTR-FIELD: passes tools/check.f --verify-only while the run rejects it E-BAD-DECLARATION (misaligned pointer field); on master too (structure-body resolution lane, 2026-12-21). Acceptance: check.f rejects it with the run's code and message, from the same layout rule (one word, no copy), with a test failing before. Depends: none. Claim: unassigned.
