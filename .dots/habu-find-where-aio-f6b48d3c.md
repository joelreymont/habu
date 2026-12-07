---
title: Find where aio-test hangs under load
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T13:55:41.744131+01:00"
---

Problem: in the full suite on a loaded spark, src/lib/aio-test.f ran 40 minutes with both threads in nanosleep and printed nothing, until stopped. Acceptance: the hanging case and its cause named from evidence, the fix landed, and aio-test ends under load. Depends: none. Claim: unassigned.
