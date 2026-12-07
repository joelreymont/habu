---
title: Make curl ready once for every task
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:52:49.886096+01:00"
---

Problem: CURL:GLOBAL-READY (src/lib/net/curl.f:587) tests GLOBAL-DONE with a plain @, calls curl_global_init, then sets the cell, so two tasks that make the process's first CURL:INIT (src/lib/net/bearer.f:1471, src/lib/secret/azure.f:199) call curl_global_init at once, which libcurl allows only in builds it marks thread-safe. Found by reading. Acceptance: one task makes the call and no other goes on before it has returned, from any first caller; a failed init is every caller's error. Depends: none. Claim: unassigned.
