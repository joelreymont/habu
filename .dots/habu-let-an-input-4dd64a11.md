---
title: Let an input bound to a literal still throw
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T01:16:43.861753+01:00"
---

Problem: an input of a word without a signature, or of a quotation literal, that is bound to a literal quotation takes that literal's knowledge that it cannot throw and which cells it leaves intact, though the caller may pass any quotation. After `: L if drop [: ;] then execute ;`, the program `variable BUF  : M ( n -- n ) [: drop [: 5 throw ;] false L BUF ;] catch drop @ ;  7 M .` loads, reads address 5 and dies with E-MEMORY-FAULT. The same comes from a call that binds it (`: SAME ( a a -- a ) drop ;  : L [: ;] SAME execute ;`), from the `if` inside a quotation literal in a word with a signature, from a loop that may run no pass (`: L 0 ?do drop [: ;] loop execute ;`), and from one whose body binds the cell and whose back edge brings a quotation that throws (`: L 0 ?do i 0= if drop [: ;] then dup execute drop [: 5 throw ;] loop drop ;`). Acceptance: an input's quotation may throw and leaves no cell intact unless the input's own type says otherwise, whatever it is bound to and wherever; a literal the same body pushes and runs keeps what is known of it, through dup and swap too; each program is rejected as a stale read, and is a case in test/catch-stale-suite.f. Depends: none. Claim: unassigned.
