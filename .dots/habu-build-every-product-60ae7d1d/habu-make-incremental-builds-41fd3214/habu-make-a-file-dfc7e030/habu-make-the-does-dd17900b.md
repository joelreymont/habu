---
title: Make the does> frame one state machine
status: open
priority: 2
issue-type: task
created-at: "2026-11-07T05:45:50.031833+02:00"
---

Problem: one does> definer's open frame is tracked by M-DOES-FRAME (src/compiler/native/definition.f:30, src/habu/t0.f:3239), DOESPEND, DOESEFF and DOES-SPLIT (src/core/checker.f:13498-13502) and the RBF frame (src/core/check-walk.f:1915), so an exit can end only some. Publication names the definer by its tail (src/compiler/native/publish.f:220, check-walk.f:2729, src/core/check-hook.f:203): `: X ( -- ) ; : QQ:X ( -- ) create 0 , does> ( -- n n ) @ dup ;` marks the global X as a definer, and `: PATCH ( -- ) X does> ( -- n ) drop 9 ; variable PV PATCH PV .` then loads and prints 9. Without QQ:X, and under `tools/check.f --verify-only`, PATCH is E-DOES-UNCREATED. Acceptance: one FSM:DEFINE machine (IDLE, OPEN, SPLIT, FINISHING) owns the frame and the definer's symbol, and replaces M-DOES-FRAME, DOES-SPLIT and DOESPEND; a spec in spec/ shows every exit closes it and pops the RBF frame once; test/certify-does-definer.f shows PATCH rejected, a wrapper of X storing no creates-effect, and QQ:X with its own facts and created text; a definer withheld for its clause alone is one report (test/native-multi-error-recovery.f:80 expects 2 today), and so is one withheld for its head in a package with the unseen mark and called from outside it. Depends: none. Claim: unassigned.
