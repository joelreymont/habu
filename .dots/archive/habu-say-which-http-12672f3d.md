---
title: Say which HTTP call was rejected and why
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T19:07:43.333368+01:00"
closed-at: "2027-01-02T07:49:19.211637+01:00"
close-reason: Each throw of E-HTTP-STATE states its call, the state and the fix
---

Problem: E-HTTP-STATE (src/lib/error.f) is one code for some thirty rejected calls and its text lists them all, 1,600 bytes, so a handler's fault line in the log names every cause and not the one that happened. Acceptance: each throw of it states, through REASON, the call, the state it met and the fix (docs/forth.md's form of a rejection), the code's own text is one short line, and a handler that calls HEADER! after its first WRITE went logs one line naming HEADER!. Depends: none. Claim: unassigned.
