---
title: Wait for room on a Windows pipe write end
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T18:51:42.310846+01:00"
closed-at: "2026-12-08T10:02:41.234523+01:00"
close-reason: "stale: no longer applies"
---

Problem: Windows POLL (src/lib/os-file/windows.f POLL) answers POLLOUT for a synchronous pipe write end whatever its fill, so FD:WRITE-FULL-UNTIL (src/lib/fd.f WAIT-OUT) on a full PIPE_NOWAIT pipe alternates EAGAIN and POLL on the CPU until the reader drains it or the deadline passes (caller: chrome.f PUT). Acceptance: POLL answers POLLOUT for a pipe write end only while the pipe has room (WriteQuotaAvailable, as the small-write lane reads it), and a write to a full pipe under WRITE-FULL-UNTIL waits without spinning, shown on pulsar. Depends: none. Claim: unassigned.
