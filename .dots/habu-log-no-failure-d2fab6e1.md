---
title: Log no failure a caller catches in net and entropy
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T17:11:41.639456+01:00"
---

net/curl.f (6 files) and entropy.f (2) call LOG; check each against LOG's contract (log.f:2-5: a throw callers catch is stated with REASON:STOP and not logged) and fix those that log a failure they throw. Found by swai's comlog lane, 2026-12-20.
