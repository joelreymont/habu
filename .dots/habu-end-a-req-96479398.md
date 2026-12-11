---
title: "End a request's retry pause at its run's deadline"
status: active
priority: 2
issue-type: task
created-at: "2026-12-11T18:14:59.200844+01:00"
---

Problem: src/lib/scrape/run.f ONWARD waits out a retry pause (1, 2, 4, 8 s) whole and only PACED then reads the run's deadline, so a pause that crosses the deadline overshoots it by up to the pause's length, though the package says no wait outlives the deadline (WITHIN-DEADLINE). Acceptance: a request whose deadline falls inside a retry pause ends late at its deadline; a case with a pause far longer than the deadline ends instead of waiting the pause out, and hangs without the change. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/stuart-pausedl.
