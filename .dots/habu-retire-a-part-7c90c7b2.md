---
title: "Test undefine of a part's word inside its package"
status: open
priority: 2
issue-type: task
created-at: "2026-11-03T13:32:02.060472+02:00"
---

Problem: no test found covers `undefine` of a part's word from inside its package, where the engine and the checker must retire the same record (src/habu/xref.f XREF-FIND-TARGET-INDEX :321; they once disagreed). Both programs are right today. `package QU package QV public : HELLO ( -- n ) 1 ; ;package undefine QV:HELLO ;package` loads. With `package QV public : HELLO ( -- n ) 2 ; ;package` before it, `QV:HELLO .` after it prints 2: the part's word was retired, not the top-level one. Inside QU the part still hides the top-level package, so a `QV:HELLO` there after the `undefine` is E-UNDEFINED. Acceptance: test/undefine-binding.f holds the three cases, and shows that a new `QV:HELLO` defined in the reopened part after the `undefine` is the one QU calls. Depends: none. Claim: unassigned.
