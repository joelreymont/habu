---
title: Find why chrome timed out on master
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T20:35:24.592491+01:00"
---

Problem: the master suite run at 59f16614 failed chrome (exit 85): 'Runtime.evaluate: no reply within the time limit', then close threw E-PROC-TIMEOUT at src/lib/browser/chrome-test.f:272 (logs /tmp/jerry-kai/batch/habu-red-7ac4n75q/pool-3647640-141-err.log); the suite waited 30 s starting while the host was loaded. Acceptance: the cause is named from a reproducer and fixed at it; no time limit is raised to pass. Depends: none. Claim: unassigned.
