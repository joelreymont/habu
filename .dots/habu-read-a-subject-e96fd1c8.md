---
title: "Read a subject's output without cached pointers"
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T12:21:35.955788+01:00"
---

Problem: src/lib/test/subject.f RUN answers its child's stdout and stderr in growing buffers, valid until the next RUN, and 10 test files keep those strs in TYPED-VARIABLE … str cells (OUT-TEXT, ERR-TEXT) read later through their own OUT$/ERR$; a read after a later RUN, or after EXITED?/REJECTED, which share RUN's buffers, reads a pointer the buffers' growth may have moved. Acceptance: SUBJECT answers the last run's text by re-reading its buffers, as CMD:OUT$ does, and no test file keeps RUN's strs in a variable. Depends: none. Claim: unassigned.
