---
title: Take a listed arena span in constant time
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T17:03:31.291083+01:00"
---

Problem: when the newest chunk has no room, FROM-SPANS (src/lib/arena.f) walks every span of the request's own size class, so a program of equal blocks, which leaves one too-small tail a chunk, walks every tail at each growth: filling 2 GiB with 1,000-byte blocks takes 10 s of CPU, quadratic in its size. Acceptance: that fill's CPU is linear in its size; no emit-test compile's peak rises. Depends: none.
