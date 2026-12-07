---
title: Load a field at its offset
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T16:26:10.413624+01:00"
---

Problem: T0's FETCH and STORE (src/habu/t0.f) take only an address in a register, so a field read is two instructions, add then load (arm64: add x11,x11,#16; ldr x11,[x11]), in every field access of every program; SPARQL:NODE has three of them in 17 instructions. Acceptance: a fetch or store whose address is a register plus a literal the target's load or store encodes is one instruction on every T0 target. Depends: none.
