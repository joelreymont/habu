---
title: "Say every fault CHROME:E-COMMAND names"
status: active
priority: 2
issue-type: task
created-at: "2026-12-17T12:00:22.282680+01:00"
---

Problem: src/lib/browser/chrome.f E-COMMAND's text says Chrome answered a command with an error, but clearance.f also throws it for the page's crash, its session's detach and an answer Chrome states it sent no headers for (UNSTATED), so its text names less than it means. Acceptance: E-COMMAND's text names each fault it is thrown for. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/clr-cmd.
