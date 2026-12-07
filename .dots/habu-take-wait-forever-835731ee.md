---
title: Take WAIT-FOREVER in every PROCESS wait
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:16:21.493325+01:00"
---

Problem: PROCESS:DEADLINE-AT throws on PROCESS:WAIT-FOREVER, so each wait that takes it turns it into MEM-MAX-N itself (src/lib/process.f CAPTURE-DEADLINE!, src/lib/browser/chrome.f DEADLINE-AT), and PROCESS:POLL, WAIT-BOUNDED and SIGNAL:WAIT reject it. Acceptance: DEADLINE-AT answers WAIT-FOREVER's deadline, the two copies are gone, and every wait of src/lib that takes ms waits without end when given it, on each platform. Depends: none. Claim: unassigned.
