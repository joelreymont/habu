---
title: "Say the candidate's map goes to bin/ with it"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T01:08:29.136940+01:00"
---

Problem: test/AGENTS.md says to copy the candidate to bin/hb before running tests but not bin/hb.map; install-e2e (exit 85) and perf-map-fixtures (exit 66) fail when only bin/hb is copied (a Maki lane, 2026-12-17). Acceptance: test/AGENTS.md (or the runner, with a named reason) says the map goes with the candidate. Depends: none. Claim: unassigned.
