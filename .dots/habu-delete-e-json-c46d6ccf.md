---
title: Delete E-JSON-READ-SURROGATE
status: open
priority: 2
issue-type: task
created-at: "2026-12-18T16:29:43.415024+01:00"
---

Problem: src/lib/json/read.f:40-42 keeps ERROR:CODE E-JSON-READ-SURROGATE, which no reader throws since a lone surrogate escape reads as U+FFFD (JSON:READ-REPLACED? marks it); src/lib/json-read-test.f:1055 names it, and Tender tests for it at tenderd/scrape/fetch.f:2195 and src/failures.f:217. Acceptance: the code, its comment and its test line are deleted once Tender's main no longer names it. Depends: Tender dropping its two uses (asked of kevin). Claim: unassigned.
