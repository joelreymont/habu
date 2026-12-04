---
title: State the cause of every rejected spawn
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T08:24:26.633384+01:00"
---

Problem: these E-PROC-SPAWN throws carry no stated text, so an uncaught one prints only the code: src/lib/process.f:550, :567, :574, :595, :1057 (THROW-CAPTURE); src/lib/spawn.f:206, :239; src/lib/process-reaper.f:131; src/lib/process-pty-handle.f:157; src/lib/browser/chrome.f:138. SPAWN's own rejection (spawn.f MISSING-FIX, SPAWN-FIX) states the program, directory, errno and fix. Acceptance: each site states what failed and the errno where there is one, in SPAWN's form, checked by one test per distinct cause a test can provoke. process-fork.f is machinery being replaced and is not extended. Depends: none. Claim: unassigned.
