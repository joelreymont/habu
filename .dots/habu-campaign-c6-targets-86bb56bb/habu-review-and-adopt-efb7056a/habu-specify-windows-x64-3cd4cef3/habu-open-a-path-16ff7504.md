---
title: Open a path of several names under a Windows handle
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T18:28:46.275176+01:00"
closed-at: "2026-12-08T10:02:41.170714+01:00"
close-reason: "stale: no longer applies"
---

Problem: OS-FILE:OPEN-AT and STAT-AT under a directory handle on Windows pass the name to NtCreateFile as it is, so a name holding / or .. is rejected (ENOENT) where Linux's openat resolves it; no caller passes one today. Acceptance: under a handle, a/b opens as Linux's openat does, and .. answers what openat answers, shown by a pulsar probe. Depends: none. Claim: unassigned.
