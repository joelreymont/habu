---
title: "Model CHROME's reader and launch"
status: active
priority: 2
issue-type: task
created-at: "2026-12-18T11:47:28.268472+01:00"
---

Problem: src/lib/browser/chrome.f has a phase enum and the STATE-WAITED flag set in READY? and tested there, which decide whether AWAIT and EVENT end at their deadline under a stream of messages; no spec covers chrome.f, and Clearance's Ends assumes each command's wait ends within its limit without checking it. A failure there hangs CLEAR past its limit (Fable review 2026-12-18). Acceptance: the reader's wait is a named machine with a spec whose runs end within seconds, and Clearance's Ends rests on it. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/stuart-chrome
