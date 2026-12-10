---
title: Move an option of a quotation through a literal
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T05:32:57.080854+01:00"
---

Problem: a literal whose body moves its input with stack words rejects a layout value holding a quotation: `: Y1 ( -- option<[ -- ]> ) [: ;] OPTION:SOME [: dup drop ;] execute ;` fails with "`a` is one cell; `option<[ -- ]>` is 2 cells", and so do `[: >r r> ;]` and `[: dup drop ;] catch` at that value; `[: ;]` at it, `[: dup drop ;]` at `option<str>`, and `: Z5 ( option<[ -- ]> -- option<[ -- ]> ) dup drop ;` are accepted. Acceptance: a literal that moves its input with stack words accepts every layout value, a quotation-holding one included, and moves it whole when run. Depends: none. Claim: unassigned.
