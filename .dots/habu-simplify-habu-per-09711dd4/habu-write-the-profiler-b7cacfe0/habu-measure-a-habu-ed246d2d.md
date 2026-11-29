---
title: Measure a Habu sampler on arm64
status: closed
priority: 2
issue-type: task
created-at: "2026-11-29T05:45:45.980938+01:00"
closed-at: "2026-11-29T06:42:45.875300+01:00"
---

Problem: the one-profiler design (parent) moves the SIGALRM sampler from arm64 assembler (src/habu/prof.f) into T0-compiled Habu; its cost per sample and its size are unknown. Acceptance: in a branch, a T0-compiled SAMPLE with a hand-written entry runs in place of master's handler on arm64, and the report gives per-sample time, hb's size and a small program's size against master's. Depends: none. Claim: unassigned.
