---
title: Resolve each required path once per load
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:24:04.460539+01:00"
---

Problem: src/core/include.f:1508 CANDIDATE calls CANONICAL (:709, realpath in CANON-N :341) before the registry test on every require: 5,758 realpath calls per warm engine build for 242 files, ~29,000 per warm Maki build (180,171 readlinkat). Acceptance: the canonical answer is remembered per spelled path for a load; realpath counts measured before/after; warm==cold. Depends: none. Claim: unassigned.
