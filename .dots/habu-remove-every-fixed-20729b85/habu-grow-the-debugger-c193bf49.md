---
title: "Grow the debugger's breakpoint and watch tables"
status: active
priority: 2
issue-type: task
created-at: "2026-12-22T19:59:17.631669+01:00"
---

Problem: src/habu/layout.f:225 BREAKPOINT:SLOTS 8 and src/habu/debug-watch.f:12 BPW-MAX 8 cap persistent breakpoints and REPL watch cells. Acceptance: any number of each; the debugger tests pass with more than 8. Census: /tmp/jerry-bugs/caps-A.md (2026-12-22, master da8fa24f; Joel 2026-12-22: "look for other caps and remove them if we don't need them"). Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-cap-debug
