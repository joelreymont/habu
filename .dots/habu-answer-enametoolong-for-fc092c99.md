---
title: Answer ENAMETOOLONG for an over-long Windows path
status: closed
priority: 2
issue-type: task
created-at: "2026-12-19T22:36:44.612574+01:00"
closed-at: "2026-12-19T22:48:02.255686+01:00"
close-reason: "An over-long relative path answers ENAMETOOLONG on Windows: GetFullPathNameW refuses only an empty or blank path, kept raw, and one too long, now ENAMETOOLONG in the access row and OS-FILE's >VERBATIM. Both give it WIDE-UNITS, the most it answers, so it never reports the pre-collapse size; windows-test.f checks the limit and one unit past it on both, passing on PULSAR."
---

Problem: on Windows, a relative path whose cwd-joined form exceeds GetFullPathNameW's 32767-unit limit fails there with error 123; the row keeps the raw path and ACCESS answers ENOENT, where Linux answers ENAMETOOLONG (rows.f:505, windows.f:287). Also, given a too-small buffer GetFullPathNameW reports the size before '.' collapse, so the row (buffer 32763) answers ENAMETOOLONG from 32738 units with a 25-unit cwd while windows.f (buffer 32767) still accepts them (stuart-fswin hunt on PULSAR, 2026-12-19, LongPathsEnabled=0). Acceptance: an over-long path answers ENAMETOOLONG on Windows as on POSIX, and the row and windows.f agree on the limit, with tests.
