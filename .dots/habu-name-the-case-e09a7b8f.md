---
title: Name the case an unexpected throw ends
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T21:35:37.898199+01:00"
---

Problem: a test file whose labelled case throws an unexpected code (src/lib/test/ T-LABEL cases, e.g. src/lib/secret/windows-test.f) ends with the bare rejection record and rc 85, naming no case. Acceptance: such a run's output names the last T-LABEL before the throw, shown on one test file. Depends: none. Claim: unassigned.
