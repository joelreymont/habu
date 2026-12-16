---
title: Fire a breakpoint once per call on a word that opens with a loop
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T23:13:15.938659+01:00"
---

Problem: a tier-0 word with no frame whose body starts with a loop head marks the head at raw offset 0, and BP* / BPN plant at the body's first instruction (src/habu/debug.f near :340-344), so the breakpoint fires on every iteration, against docs/debugging.md's "`' WORD BP*` fires on every call". Acceptance: BP* on such a word fires once per call on arm64 and x86-64; a test shows it. Depends: none.
