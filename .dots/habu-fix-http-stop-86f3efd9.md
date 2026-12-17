---
title: Fix http STOP-MANY-CASE hang from the block heap claim
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T21:13:12.851926+01:00"
---

Problem: master c3da80e8's http suite hangs in src/lib/net/http-test.f STOP-MANY-CASE (:3894, 'and no thread but the main one'): two threads stay in epoll_wait with a LISTEN socket and a self-connected pair open; first bad commit a9dd07e5 (block heap claim), b47fda80 passes. Acceptance: http passes on master's engine 3 runs of 3 on neubau, cause fixed in the heap. Depends: none. Claim: agent=carl workspace=.jj-ws.noindex/carl-hh (hunt).
