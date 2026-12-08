---
title: Keep a stale pipe slot from a reused handle
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T18:28:46.264894+01:00"
closed-at: "2026-12-08T10:02:41.121651+01:00"
close-reason: "stale: no longer applies"
---

Problem: in src/lib/aio/windows.f a slot is keyed by handle value; if a child's duplicate keeps task A's pipe read pending after A closes the handle, and A's next pipe takes the same value, Q-ARM keeps the stale slot (the new handle is never watched) and Q-DISARM can block in OVL-CANCEL's waiting GetOverlappedResult (found by reading). AIO:FORGET, which every socket close calls (src/lib/aio.f FORGET), reaches Q-DISARM, so a closing socket with no row whose value a stale pipe slot holds blocks its closer the same way. Acceptance: reproduced on pulsar or shown impossible from the code; if reproduced, a pipe closed while armed never leaves a slot a later handle meets. Depends: none. Claim: unassigned.
