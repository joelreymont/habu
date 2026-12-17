---
title: Keep a float parameter read in a leaf loop in its d register
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T16:24:25.884380+01:00"
---

Problem: a float parameter that arrives in an integer pass register (x9) and is read as a float in a call-free loop moves twice per turn: the body's CROSS moves the cell to a float vreg (fmov d17, x9) and HEAD-RESTORE copies it back into the integer vreg the head kept (fmov x9, d17) at the back edge (found by the float loop-head lane; e.g. {: b:r n:n :} 0.0 n begin dup 0 > while swap b f+ swap 1- repeat drop). Acceptance: such a cell is moved to a float vreg once at the loop's entry and the head keeps that, so the loop body has no fmov between register files; a code-dump test failing on master's engine; arm64 first with x86-64 and Wasm byte-identical; the 9351 programs identical. Depends: the float loop-head change (HEAD-FLOATS) landing.
