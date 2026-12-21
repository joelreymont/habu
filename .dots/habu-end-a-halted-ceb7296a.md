---
title: End a halted DNS lookup at once
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T08:14:24.265742+01:00"
---

Problem: after a halt during a DNS lookup, CURL:PERFORM ends within about a second (change vltwrvosrurv), but the halted task's CURL:CLEANUP then waits out the lookup: curl_multi_cleanup joins libcurl's threaded resolver (measured: an 8 s lookup made CLEANUP take 6974 ms; CURLOPT_QUICK_EXIT changed nothing; master took the same). Every production caller cleans up in a finally, so a halt during DNS still waits for the lookup. Acceptance: the bundled libcurl resolves with c-ares (whose lookups cancel without a thread), built and placed in every host's habu-bundle as docs/bootstrap.md says, and a test shows a halt during a slow lookup ends the task, cleanup included, within about a second. Depends: none. Claim: unassigned.
