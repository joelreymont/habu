---
title: Keep one NS-PER-MS and NS-PER-S, in TIME
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T23:00:41.892943+01:00"
---

Problem: 33 files define their own '1000000 constant NS-PER-MS' or '1000000000 constant NS-PER-S' (list: rg -l 'constant NS-PER-(MS|S)\b' src test tools), PROCESS exports one that 10 files call as PROCESS:NS-PER-MS, and TIME (src/lib/time.f:10), which owns MONO-NS, keeps its own private. Acceptance: TIME exports NS-PER-MS and NS-PER-S; every other definition outside the shelved Windows and x86-64 files (src/os/*-x86-64/rows.f, src/lib/os-file/windows.f, src/lib/os-task/windows.f) is gone and its uses say TIME:; the suites of the changed files pass. The shelved files follow when their targets resume. Depends: none. Claim: unassigned.
