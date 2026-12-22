---
title: "Grow the debugger's watch table"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-22T19:59:17.631669+01:00"
closed-at: "2026-12-22T20:29:52.995781+01:00"
close-reason: The watch table grows by doubling a heap block; the debugger tests pass with nine watch cells.
---

Problem: src/habu/debug-watch.f:12 BPW-MAX 8 caps REPL watch cells. Acceptance: any number of watch cells; the debugger tests pass with more than 8. Census: /tmp/jerry-bugs/caps-A.md (2026-12-22, master da8fa24f; Joel 2026-12-22: "look for other caps and remove them if we don't need them"). Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-cap-debug
