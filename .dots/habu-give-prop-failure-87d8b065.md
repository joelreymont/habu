---
title: Give PROP failure reasons and signed draws
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:21:24.220179+01:00"
---

Problem: seven test files hand-roll failing with a reason; signed draws shrink to the wrong end; RND% over 2^31 draws a wrong range; noted control bytes print raw. Design /tmp/jerry-kai/propstd-design.md §3, §6 lanes A-G. Joel approved names (2026-12-02): PROP:FAIL ( str -- ), PROP:AGREE ( n n str -- ), PROP:AGREE$ ( str str str -- ), PROP:BETWEEN ( n n -- n ); NOTE-BYTES cut: PROP:NOTE escapes control bytes. Acceptance: lanes A-G landed. Depends: none. Claim: unassigned.
