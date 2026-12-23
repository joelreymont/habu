---
title: A peephole pass for x86-64 tier 0
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T20:18:13.409872+01:00"
---

Problem: only arm64's tier-0 emitter has a peephole pass (t0-arm64.f:9-20); x86-64's (t0-x64.f) emits without one. Source: Joel 2026-12-23 "why is x86 different from arm? should it not be the same?"; census of master 13f6ac5d. Acceptance: x86-64's tier 0 applies the same rewrites where x86-64 has them, measured on a program's code size and time. Depends: none. Claim: unassigned.
