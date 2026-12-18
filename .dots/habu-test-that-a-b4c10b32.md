---
title: Test that a queued Chrome event precedes a later one
status: active
priority: 2
issue-type: task
created-at: "2026-12-18T11:47:19.582508+01:00"
---

Problem: Clearance's queue variable, QueueMax, QueueFirst and Clearance-queue.cfg check CHROME:EVENT's order (src/lib/browser/chrome.f's queue), a general client, not CLEAR; chrome-test.f shows a queued event is delivered but not that it comes before a later pipe event. Joel 2026-12-18: "no single run should take more than a few minutes. the bare minimum needed!"; Fable review the same day. Acceptance: a chrome-test.f case asserts a queued event is delivered before a later pipe event, and fails when the queue is read after the pipe. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/stuart--that-.
