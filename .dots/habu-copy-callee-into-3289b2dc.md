---
title: "Copy CALLEE into a cross-built program's FFI calls"
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T17:33:07.185471+01:00"
---

Problem: a cross-build keeps CALLEE and the other FFI target words laid (src/habu/t0.f COPY-WORD?), so every FUNCTION: call of a cross-built program pays a bl/ret to CALLEE and two more instructions that a native build copies in (RCA 2026-12-22); a cross-build's host walk could refuse to replay a DNAME-TARGET record instead of refusing to copy it. Acceptance: a cross-built program's CALL-k holds CALLEE's code as a native build's does, with the target word's rejection at a host caller kept; cross-engine-build passes. Depends: habu-copy-ffi-calls-66406eb5. Claim: unassigned.
