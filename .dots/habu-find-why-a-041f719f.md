---
title: Find why a Chrome group survives SIGKILL
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T02:26:15.258230+01:00"
---

Problem: src/lib/browser/chrome.mjs reported "Chrome process group survived SIGKILL" in a run of Zen's browser tests (Zen change nloqnyvz, under load on spark); a process group that outlives SIGKILL is either a process in another group or a reap the check does not wait for, and its cause is not known. Acceptance: a reproducer shows which process outlived the kill and why, and chrome.mjs stops every process it starts, the check passing under load; or the dot closes with the evidence that the message was wrong. Depends: none.
