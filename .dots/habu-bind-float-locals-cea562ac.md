---
title: Bind a replayed word's float locals in float registers
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T00:00:15.512036+01:00"
---

Problem: a copy word replayed in its caller binds a local filled from memory into an integer vreg (src/habu/t0.f LOWER-STEP passes false to BIND-GROUP), because NDICT:STEP-BIND records only the bind's cell count, not whether it is float. `: SQ2 ( r -- r ) {: y:r :} y y f* ;  : Q ( r -- r ) [: 2.0 f* ;] execute SQ2 ;` replays SQ2 in Q as `ldr x9,[x19,#-8]!; fmov d16,x9; fmul d16,d16,d16`. A compiled word's float bind already fills into float registers on arm64 (CHECK:LOCW-FL@, BIND-CELLS). On x86-64 and wasm the moves come from tier 0 having no float vregs there, which habu-keep-floats-in-c277c8a5 carries. Acceptance: on arm64 a replayed copy word's bind filled from memory goes to a float register, with no fmov before its float operations; a saved object of the older step form is rejected as other step-code changes reject one; the suites that run tier 0 pass. Depends: none. Claim: unassigned.
