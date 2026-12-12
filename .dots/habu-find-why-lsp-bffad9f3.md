---
title: Find why lsp-boundary answers references before an edit under load
status: active
priority: 2
issue-type: task
created-at: "2026-12-12T16:10:23.581600+01:00"
---

Problem: Habu's lsp-boundary suite, case references-partial-edit (tools/lsp-test-lib.f), failed once in the full suite on master e6d42fb7: request 3 (references) was answered with a pre-edit result instead of -32801 after x.f's edit; it passed 6 of 6 run alone on e6d42fb7 and on b1390c0c. Either the test sends the edit after the answer can already have finished, or the server answers a request with state an edit it has read should have cancelled. Acceptance: the cause found and fixed there (the test waits for its condition by event, or the server cancels as the protocol says), shown by a run that reproduces the failure before the fix and none after under the same load. Depends: none. Claim: agent=stuart-worker workspace=.jj-ws.noindex/lsp-race.
