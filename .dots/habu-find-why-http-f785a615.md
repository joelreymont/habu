---
title: "Find why http's STOP-MANY-CASE waits for threads that never end"
status: open
priority: 2
issue-type: task
created-at: "2026-12-18T19:24:39.532770+01:00"
---

Problem: on neubau (load about 12-30), master c3da80e8's engine hung in src/lib/net/http-test.f STOP-MANY-CASE at 'and no thread but the main one' (near :3894, polling /proc/self/task until one thread is left) for 336 s until SIGTERM (carl's neubau /tmp/carl-sbm2/mhttp.log; the SB candidate hung at the same case, http2.log). Seven later runs on d0c1c62d-based engines finished in 14 s (/tmp/jb-sb). Which threads stayed, and why, is not known. Acceptance: the threads left named from a hung run (reproduced under load or repetition, or from a core/thread dump of one), the cause found and fixed at it, and the case finishing every time in a long repetition under load. Depends: none. Claim: unassigned.
