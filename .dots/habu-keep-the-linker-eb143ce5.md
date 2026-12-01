---
title: "Keep the linker's process-only cells out of saved images"
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T08:21:45.142151+01:00"
---

Problem: src/habu/linker.f's heap vector cells (TYPED-VARIABLE ... ^VEC:vector<u8> at linker.f:207-246, OLD-RECS and TOUCHED among them) hold pointers valid only in the process that made them, yet none is SCRATCH-ONLY, against docs/forth.md:1567 ("A value valid only in its process stays out of the saved image"); link-kernel.f:116 KOBJ-CELL shows the form. Acceptance: every process-only cell in src/habu/linker.f and src/habu/link-*.f is SCRATCH-ONLY or storage no build saves; the engine fixpoint holds. Depends: none. Claim: unassigned.
