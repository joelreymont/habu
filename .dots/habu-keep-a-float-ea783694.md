---
title: Keep a float local an inner leaf loop reads in d when no vreg holds it
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T17:22:16.985493+01:00"
---

Problem: when an outer loop calls and an inner call-free loop reads a float local that no vreg holds at the inner head, every inner turn runs ldr x9 from its slot and fmov d17, x9: the slot's class is integer because the bind stored it from x9, and the head keeps nothing for a cell no vreg holds (found by the review of the float-argument change; master and that change behave the same). Acceptance: such a cell is loaded into a float vreg at the inner loop's entry and kept by its head, so the inner body neither loads it nor crosses register files; a code-dump test failing on master's engine; arm64 first with x86-64 and Wasm byte-identical; the 9351 programs identical. Depends: the float-argument change (HEAD-CROSS) landing.
