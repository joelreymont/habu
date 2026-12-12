---
title: "Check a literal's range where a quotation returns it"
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T05:48:15.851461+01:00"
---

Problem: `: Q ( -- u8 ) 300 ;` is rejected ('literal `300` does not fit `u8`'), but `: Q ( -- [ -- u8 ] ) [: 300 ;] ;` and `: Q ( -- u8 ) [: 300 ;] execute ;` load on master, and running the first prints 300 as a u8, against docs/forth-card.md ('passes into ... a declared output only when its value fits'). Acceptance: a literal that does not fit the type a quotation's output is declared or passed as is rejected where the literal stands, with the top-level message; fitting literals still load; a test in test/ptr-elem-test.f or the literal-range tests; the 9351 checker programs keep every verdict; Zen's and Tender's suites load and pass with the candidate before an install (a new rejection). Depends: none.
