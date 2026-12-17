---
title: End a command whose target crashes
status: active
priority: 2
issue-type: task
created-at: "2026-12-17T23:34:20.895372+01:00"
---

Problem: Chrome writes Inspector.targetCrashed on a crashed target's session and never answers a command sent there, nor detaches it (feature review probe, 2026-12-17), so CHROME:AWAIT waits out COMMAND-MS and CLEAR throws E-FS-TIMEOUT 30 s past its limit, its reason hiding the crash; CLEARANCE keeps a crashed frame among those it looks in, so every later look meets it. Acceptance: a command whose session's target crashes before its reply throws CHROME:E-COMMAND at the crash; a frame whose target crashes is forgotten, so no later look addresses it; a test shows each; spec/Clearance.tla's NavRead lets the page's crash end Page.navigate's wait, and ClearanceFollows' Line grants a throw only to TICK's box line, checked by TLC on norbert's yes. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/crash-end.
