---
title: Reject a cell fetch through a byte pointer typed later
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T08:15:16.811153+01:00"
---

Problem: a cell @ or ! is accepted on a pointer whose pointee is typed u8/u16/u32 only after the token (through a quotation literal's or unsigned word's input, or a generic signed word): the byte-pointer check (ROW-TOP-BYTE-PTR?, src/core/checker.f:20470, :20496) reads the pointer's type only at the token, and RAW-BLOCK?'s TVK-CELL arm (:4976-4981) and the UNSIZED arm accept the later binding, so 8 bytes are read or written at a byte address. Reproducer: ': RUNU8 ( ^u8 [ ^u8 -- u8 ] -- u8 ) execute ; : B8 ( ^u8 -- u8 ) [: @ ;] RUNU8 ;' and ': G ( ^t -- t ) @ ; : CG8 ( ^u8 -- u8 ) G ;' check with rc 0. Acceptance: every such program is rejected with the message a direct '( ^u8 -- u8 ) @' gets; programs that bind a cell-wide pointee keep checking. Depends: none. Claim: unassigned.
