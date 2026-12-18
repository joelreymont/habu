---
title: "Close a WS run's accepted sockets when STOP kills it before SERVE"
status: open
priority: 2
issue-type: task
created-at: "2026-12-18T19:16:57.410356+01:00"
---

Problem: src/lib/net/ws.f SERVE (near :1316) registers CLEANUP with TASK:AT-EXIT on its own task; if WS:STOP (near :1770) kills WS's task before it reaches that line, CLEANUP never runs and sockets ACCEPT opened while the task was starting are never closed (found by reading, carl 2026-12-18; needs the task held off the CPU for GOODBYE-MS + STOP-MARGIN-MS). Acceptance: CLEANUP is owed from the moment the run's task exists (registered on WS-TASK before TASK:ACTIVATE, or STOP closing what a run that never served opened), so every path out of a started run closes its sockets; spec/WsSocket.tla models the start if it models the run's task, checked as spec/README.md says (TLC through norbert); a test that kills the task before SERVE registers (a hook or a held start) and finds no socket left open. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-wsclean.
