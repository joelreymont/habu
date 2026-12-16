---
title: Test that a rollback clears a remembered record symbol
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T15:46:18.997974+01:00"
---

Problem: RSYM-CUT (src/core/checker.f, since e13693d4) clears entries whose remembered symbol a rollback retires (SYM-REWIND), so a record never binds a symbol number later reused for another word; no test shows it, and the 9351 programs and the Zen load never reach a clearing scan (Zen made 0, a verify run 1 that zeroed nothing shown). Acceptance: a checker-soundness (or check-run) case where a frame interns a symbol, a record older than the frame binds to it, the frame rolls back, a new symbol reuses the number, and the record's next bind is still right; it fails on a throwaway build whose RSYM-CUT does nothing. Depends: none.
