---
title: "Find why a look's DOM command goes unanswered"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-17T13:11:18.299571+01:00"
closed-at: "2026-12-17T14:13:30.418386+01:00"
---

Problem: when a challenge's page reloads while one of CLEAR's looks has a command in flight on a frame's session, Chrome detaches that session and drops the command, with no reply and no error, so CHROME:AWAIT waits out COMMAND-MS (30 s) and CLEAR throws E-FS-TIMEOUT (clearance suite's SOLVED and TICKED, 12-17, at load 77 and under burners; hunt /tmp/stuart/look-hunt/runs/nav-s9.log); CLEARANCE:ON-EVENT also keeps a detached frame in STATE-FRAMES, so later looks still address it. Acceptance: a command whose session detaches before its reply throws CHROME:E-COMMAND at the detach; a frame whose session detaches is forgotten; the clearance suite passes. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/look-fix.
