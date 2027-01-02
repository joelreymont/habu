---
title: Wait on any number of Windows pipes in one task
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T19:59:17.967076+01:00"
---

Problem: on Windows one task waits on at most 63 pipes (SLOT-MAX, src/lib/aio/windows.f:71, MAXIMUM_WAIT_OBJECTS less the wake event), and OS-FILE:POLL answers EINVAL past 64 handles that wait (MAX-WAIT, src/lib/os-file/windows.f). Joel 2026-12-22: "look for other caps and remove them if we don't need them". Design: a task's pending reads all name one event of the task, so a wait takes two handles, the wake and that event. ReadFile resets the event as it begins, which can lose another read's signal, so the task looks at every read's OVERLAPPED (its Internal field leaves STATUS_PENDING before the event is set) after its last ReadFile and before it waits. A read's record lies where it was made until its read ends, since the kernel writes there, and no completion port serves, since a handle stays with its first one for good. Acceptance: one task waits on 200 pipes and gets exactly those written to, and POLL waits on 100; the Windows aio tests pass on pulsar; a spec of the reset, look and wait passes TLC. Depends: TLC, which norbert runs. Claim: unassigned.
