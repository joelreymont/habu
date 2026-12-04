---
title: "Let a payload-free variant take its consumer's width"
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T13:39:04.279709+01:00"
---

Problem: OPTION:NONE stored into an option<str> cell (`4 TYPED-BUFFER VALS option<str>`, `OPTION:NONE at VALS !`) or bound to an option<str> local (`OPTION:NONE {: o:option<str> :}`) is rejected E-MISMATCH, "`a` in `NONE`'s effect is one cell; `str` is 2 cells", though NONE carries no a; the same call in a word whose effect names option<str> is accepted, so Zen src/server/mcp.f keeps NO-ARG ( -- option<str> ) OPTION:NONE ; only to get past the checker. Acceptance: both forms check and run with the option<str> layout, a test seen to fail first holds them, and Zen's NO-ARG is deleted. Depends: none. Claim: unassigned.
