---
title: Require an absolute Windows path
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T09:48:43.335200+01:00"
---

Problem: src/core/include.f:1558 SELECT treats only a leading / as absolute, so on Windows a require of C:/x/../main.f searches it under the current root and main.f's own relative requires fail with E-MISSING-SOURCE (dots on Windows: 26 harness cases). Acceptance: on Windows a require of an absolute drive or UNC path loads that file and resolves its relative requires from its directory, as a leading / does elsewhere. Depends: none. Claim: unassigned.
