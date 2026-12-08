---
title: "Wait on a Windows child's end in POLL"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T14:33:28.530692+01:00"
closed-at: "2026-12-08T10:02:41.246431+01:00"
close-reason: done on master
---

Problem: OS-PROCESS:WATCH on Windows answers the child's process HANDLE, but os-file/windows.f HANDLE-REVENTS waits only on pipes and answers any other handle at once, so process.f AWAIT-END (its one caller) would not wait for the child's end. Latent while Windows CATCHES? answers false. Acceptance: on Windows, POLL on WATCH's handle sleeps until the child ends and then reports it readable. Depends: none.
