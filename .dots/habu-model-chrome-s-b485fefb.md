---
title: "Rest Clearance's Ends on Chrome's"
status: active
priority: 2
issue-type: task
created-at: "2026-12-18T11:47:28.268472+01:00"
---

Problem: spec/Clearance.tla's Ends assumes each command's wait in src/lib/browser/chrome.f ends within its limit without checking it, while spec/Chrome.tla's Ends checks that wait, CHROME's WAITS table. A wait that does not end hangs CLEAR past its limit (Fable review 2026-12-18). Acceptance: Clearance's Ends rests on Chrome.tla's Ends. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/stuart-chrome
