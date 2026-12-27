---
title: Open a source file or kept root with no check-then-open window
status: closed
priority: 2
issue-type: task
created-at: "2026-12-26T17:13:53.268032+01:00"
closed-at: "2026-12-27T10:25:19.718196+01:00"
---

Problem: STAMP-SOURCE (src/core/include.f, ~:2092 at the canon change) rejects a stream by lstat64 before the open that would block on it, and the canon change's REAL! lstat64s a kept root before open-rd; a FIFO swapped in between the two calls blocks hb forever, and a directory swapped in is held under the old id. The core has no open that fails fast on a non-directory or a FIFO (open-rd sets only O_CLOEXEC; open lacks O_CLOEXEC; no fstat primitive). Acceptance: neither open can block on anything swapped in at any moment, and the held root's id is read from the descriptor it holds. Depends: the canon change (kqyuwttskvwl) landing. Claim: unassigned.
