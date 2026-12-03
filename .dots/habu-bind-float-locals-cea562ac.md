---
title: Bind float locals in float registers
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T00:00:15.512036+01:00"
---

Problem: tier 0 binds a local filled from memory into an integer vreg (src/habu/t0.f BIND-CELLS, false ALLOC), since t0 reads no type and a moving word's fill goes to integer (t0.f:342); a float local is then moved by fmov (arm64) or movq (x86-64) before every float operation that reads it, e.g. {: a:r b:r c:r :} a b f* c f+ shows a move between mulsd and addsd. Acceptance: a word binding float locals from memory keeps them in float registers, with no move between its float operations on arm64 and x86-64, and the suites that run tier 0 pass. Depends: none. Claim: unassigned.
