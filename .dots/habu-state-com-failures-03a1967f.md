---
title: State COM failures on the throw, not the log
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T17:11:41.625820+01:00"
---

com.f FAIL-BY (:357-360) writes '<stamp> error com: HRESULT ...' to stderr with LOG:ERROR before E-COM throw, for failures callers catch; LOG's contract (log.f:2-5) says such a throw is stated with REASON:STOP and not logged, and no program setting silences error level. Reproducer: swai's /tmp/stuart-comlog/habu-report.md. Requested by swai, 2026-12-20.
