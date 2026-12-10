---
title: Fail the suite on a source file over 2,000 lines
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T22:15:44.559869+01:00"
---

Problem: Joel agreed (norbert 2026-12-10, /tmp/norbert-split-files.md): hand-written source and test files stay at or under 2,000 lines, since agents spend about half their calls finding and reading code in slices of very large files (src/core/checker.f is 31,948 lines). Acceptance: a test in Habu's suite, written in Habu, fails on any tracked hand-written source or test file over 2,000 lines; generated data (src/lib/encoding/data.f, src/lib/unicode/decompose-data.f, case-data.f, class-data.f) and vendored code are exempt by an explicit list in the test; today's oversized files pass only through the test's list of files still to split, each entry naming its split dot, a list that may only shrink; AGENTS.md has one line naming the limit and the test. Depends: none. Claim: unassigned.
