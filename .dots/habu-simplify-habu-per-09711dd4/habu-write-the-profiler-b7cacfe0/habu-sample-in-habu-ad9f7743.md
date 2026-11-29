---
title: Sample in Habu on both machines
status: open
priority: 2
issue-type: task
created-at: "2026-11-29T05:45:56.584931+01:00"
blocks:
  - habu-write-the-profiler-d5fb88c2
---

Problem: the SIGALRM sampler is arm64 assembler in src/habu/prof.f and a weaker x86-64 twin in src/habu/prof-x64.f (one sample per signal, a walk capped at PROF-WALK-CELLS, C samples uncharged, ticks counted on any thread). Acceptance: SAMPLE, typed Habu, is the only sampler on both machines; prof-x64.f and the arm64 handler are deleted and prof-abi.f is folded into prof.f; GDB-PROFILER* pass on both machines; a profiled Tender load's sample total equals its armed ms; a sample that takes longer than the interval never stops the program (the next one fires an interval after the last ends), so a 32000-deep recursion profiled at 10 kHz finishes, which master's handler and a T0 prototype both fail. SAMPLE answers true only from a sample whose saved region register is DATA, never from foreign code, since the entry restores that register for LIMIT. Depends: the control side. Claim: unassigned.
