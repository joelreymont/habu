---
title: "Clear a does word's occurrences on x86-64 as on arm64"
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T09:31:50.946806+01:00"
---

Problem: arm64's does> patch (src/habu/habu1.f EMIT-DEF-OCC-OVERLAP, (DEF-OCC-BEFORE)/(DEF-OCC-AFTER)) clears and re-issues the occurrences of records whose code the patch covers, but x86-64's DOES-PATCH-BODY (src/habu/kernel-x64.f near :4280) does neither, so on x86-64 a record can keep claiming bytes a created word's patch rewrote. Acceptance: x86-64 keeps occurrences as arm64 does, through the same shared rule rather than a second copy; a test that a created word's bytes name it on both machines (pulsar for x86-64); the x86-64 cross-builds and the profiler suites pass on both. Depends: none.
