---
title: "Name the callers of a build's FFI calls in a profile"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T14:18:38.376358+01:00"
---

Problem: a cold engine build's profile (tools/build-profile.f -- --engine; /tmp/jerry-kai/prof/p1 and p2 build.txt) charges 25-33% of its samples to FFI:ffi-call-3 with no caller named, so the profile cannot say which calls the build waits on, the question docs/debugging.md 'Profiling the build' says the profiler answers. Acceptance: in a build profile, an FFI call's samples are charged to the Habu word that made the call, through its callers, and the build's FFI time is named by them. Depends: none. Claim: unassigned.
