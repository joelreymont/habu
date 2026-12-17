---
title: End a command whose target crashes
status: closed
priority: 2
issue-type: task
created-at: "2026-12-17T23:34:20.895372+01:00"
closed-at: "2026-12-18T09:29:58.213650+01:00"
---

Problem: Chrome writes Inspector.targetCrashed on a crashed target's session and never answers a command sent there, nor detaches it (feature review probe, 2026-12-17), so CHROME:AWAIT waits out COMMAND-MS and CLEAR throws E-FS-TIMEOUT 30 s past its limit, its reason hiding the crash; CLEARANCE keeps a crashed frame among those it looks in, so every later look meets it. Chrome brings a crashed iframe back on the same session, writing Inspector.targetReloadedAfterCrash there. Acceptance: a command whose session's target crashes before its reply throws CHROME:E-COMMAND at the crash; a frame whose target crashes is not looked in until Inspector.targetReloadedAfterCrash on its session, then is looked in again, and only its detach forgets it; a SEND on a session whose detach, or crash with no reload after it, is already queued throws E-COMMAND at once; a test shows each; spec/Clearance.tla's NavRead lets the page's crash end Page.navigate's wait, and ClearanceFollows' Line grants a throw only to TICK's box line, checked by TLC on norbert's yes. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/crash-end.
