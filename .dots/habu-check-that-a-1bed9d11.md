---
title: "Check that a stream's end wakes its waiting owner"
status: open
priority: 2
issue-type: task
created-at: "2026-12-05T20:52:08.548383+01:00"
---

Problem: src/lib/net/curl.f SETTLE wakes a stream's owner at its end (change srkrrtnx, unlanded), and CURL:ENDED? callers park until it (curl-test.f CASE-STREAM-END-WAKE), but spec/ModelCall.tla models no owner that parks for a streamed call's end, so a copy whose Finish drops Wake fails no property. Acceptance: ModelCall.tla models that owner's park and a property that it ends; the copy without Wake in Finish fails it under TLC; spec/README.md says so. Depends: none. Claim: unassigned.
