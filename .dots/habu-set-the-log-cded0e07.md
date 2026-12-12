---
title: Set the log level from a program
status: active
priority: 2
issue-type: task
created-at: "2026-12-12T18:12:45.256373+01:00"
---

Problem: src/lib/log.f reads its level only from HABU_LOG_LEVEL, once, so a program cannot take its level as an argument (Joel: use cli args instead of env vars); Tender's live.f must run its trials at debug. Acceptance: a public LOG word sets the level, whether or not the setting was read yet, and log-test shows lines below it dropped and at it written. Depends: none. Claim: agent=stuart-worker workspace=.jj-ws.noindex/log-level.
