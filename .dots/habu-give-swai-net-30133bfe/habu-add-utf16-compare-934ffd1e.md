---
title: "Add UTF16:COMPARE"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-03T12:47:40.059505+01:00"
closed-at: "2026-12-03T13:51:34.648043+01:00"
---

Problem: .NET's ordinal string order is UTF-16 code-unit order; a character above U+FFFF sorts before U+E000..U+FFFF there and after it in UTF-8 byte order (swai Engine.fs:210, Report.fs:86). Acceptance: UTF16:COMPARE ( str str -- n ) in src/lib/utf16.f answers -1, 0 or 1 in UTF-16 code-unit order; a test covers a supplementary character against U+E000. Depends: none. Claim: unassigned.
