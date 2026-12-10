---
title: Pass the type-decl suite on master
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T03:46:40.370635+01:00"
---

Problem: an engine built from master c9bfe930 fails `bin/hb --load test/run.f -- type-decl` at asserts 151, 154, 157, 162, 165 and 168 (assert: expected true got false); the cause is not known. Acceptance: type-decl passes on an engine built from master. Depends: none. Claim: unassigned.
