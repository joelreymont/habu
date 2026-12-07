---
title: Wait for Chrome without a clock in its tests
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:38:47.668614+01:00"
---

Problem: src/lib/browser/chrome-test.f bounds each browser answer by LIMIT-MS (30 s), because CHROME:SEND has no unbounded wait: PROCESS:WAIT-FOREVER throws in DEADLINE-AT (src/lib/browser/chrome.f:627, :645), so a busy host fails the test. Acceptance: CHROME's waits take PROCESS:WAIT-FOREVER as every other wait of src/lib does, and chrome-test.f passes it wherever the limit is not what the case tests. Depends: none. Claim: unassigned.
