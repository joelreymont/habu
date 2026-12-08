---
title: Make the does> frame one state machine
status: open
priority: 2
issue-type: task
created-at: "2026-11-07T05:45:50.031833+02:00"
---

Problem: one does> definer's open frame is tracked by M-DOES-FRAME (src/compiler/native/definition.f:30, src/habu/t0.f:3239), DOESPEND, DOESEFF and DOES-SPLIT (src/core/checker.f:13498-13502) and the RBF frame (src/core/check-walk.f:1915), so an exit can end only some. Acceptance: one FSM:DEFINE machine (IDLE, OPEN, SPLIT, FINISHING) owns the frame and the definer's symbol, and replaces M-DOES-FRAME, DOES-SPLIT and DOESPEND; a spec in spec/ shows every exit closes it and pops the RBF frame once; a definer withheld for its clause alone is one report (test/native-multi-error-recovery.f:80 expects 2 today), and so is one withheld for its head in a package with the unseen mark and called from outside it. Depends: none. Claim: unassigned.
