---
title: Call Windows functions of more than eight arguments
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T12:02:03.436962+01:00"
closed-at: "2026-12-02T12:49:00.308178+01:00"
---

Problem: the Windows FFI passes at most eight arguments, which excludes NtCreateFile (11) and CreateProcessW (10). Acceptance: a windows-x86-64 FUNCTION: of eleven arguments passes the fifth and later on the stack per the Win64 ABI, shown by a call whose answer depends on its last argument. Depends: none. Claim: unassigned.
