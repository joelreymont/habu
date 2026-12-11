---
title: "End a request's pacing wait at its run's deadline"
status: active
priority: 2
issue-type: task
created-at: "2026-12-11T18:21:15.677448+01:00"
---

Problem: src/lib/scrape/run.f PACED waits out the run's spacing (PACE-END) whole before it reads OUT-OF-TIME?, so a spacing that crosses the run's deadline overshoots it by up to the spacing; ONWARD's retry pause was fixed the same way in 2661b147 (PAUSE-END). Acceptance: a request whose deadline falls inside its pacing wait ends late at the deadline; a case with a spacing far longer than the deadline ends instead of waiting it out, and hangs without the change. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/stuart-pacedl.
