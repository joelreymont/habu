---
title: "Accept BUFFER sized by a structure's BYTES in the check"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:52:36.354987+01:00"
---

Problem: `BUFFER raw SX:BYTES` inside a STRUCTURE, with SX a STRUCTURE declared before it, loads, and --verify-only rejects it with E-BAD-DECLARATION. TDECL-ADDR-REG (src/core/sumtype.f:2217), which replays a declaration for the check, registers the generated words' effects and not BYTES's value. Acceptance: --verify-only accepts the program and gives BYTES the value the load does; a case beside the other BUFFER cases holds it. Depends: none. Claim: unassigned.
