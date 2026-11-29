---
title: Make the profiler tests machine-neutral
status: closed
priority: 2
issue-type: task
created-at: "2026-11-29T05:45:56.597839+01:00"
closed-at: "2026-11-29T13:44:05.741290+01:00"
blocks:
  - habu-sample-in-habu-ad9f7743
---

Problem: test/x86-64-kernel-prof.f holds x86-only profiler cases written for arm64's weights that have never run, and docs/debugging.md:296-301 lists x86-64 exceptions the one sampler removes. Acceptance: the profiler cases run unchanged on both machines and the doc states no machine exceptions. Depends: the Habu sampler. Claim: unassigned.
