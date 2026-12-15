---
title: "Raise a rebound variable's marks again"
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T10:28:15.208179+01:00"
---

Problem: CALL-AGAIN's REBIND-AGAIN (src/core/checker.f near :9164) binds a variable again after U-UNDO has taken back the scope and linear marks earlier walks raised, and its comment says the bind is judged again, but it checks only RAW-BLOCK?: no scope or linear walk runs on the rebound term, so a value a live scope or a linear rule must reach may go unchecked (found by the spread lane, /tmp/jb-spread2; not reproduced). E-I-TV (near :19027) raises a RECURSE variable's scope mark when it may already be bound, and RV! (near :6604) binds a row without the linear spread, each a place a mark may miss a bound term. Acceptance: for each of the three, a program that would be wrongly accepted is built or the reason none can exist is shown from the code; each wrong acceptance found is fixed at its cause with a test that fails on master (in checker-soundness), every other verdict and message unchanged on the 9351 programs, the nine suites pass; a comment that says what the code does not is corrected. Depends: none.
