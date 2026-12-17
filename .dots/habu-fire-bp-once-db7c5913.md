---
title: Fire BP* once per call on a loop-opening word on x86-64
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T01:29:57.328229+01:00"
---

Problem: a tier-0 x86-64 word with no frame whose body starts with a loop head marks the head at raw offset 0, and BP* / BPN plant int3 at the body's first byte (src/habu/debug.f DIRECT), so the breakpoint fires on every iteration, against docs/debugging.md's "`' WORD BP*` fires on every call". arm64 fills PLACE:NOP-XT, so CLOSE (src/habu/t0-place.f) puts a NOP before such a unit; x86-64 leaves NOP-XT unset. Acceptance: BP* on such a word fires once per call on x86-64; test/engine-stack-debugger.f's "leaf that opens with a loop" case passes there. Depends: an x86-64 host; Joel 2026-12-16 (interview): x86-64 work waits while pulsar is unreachable.
